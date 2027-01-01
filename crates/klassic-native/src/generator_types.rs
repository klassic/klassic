//! Interned value types are local to one emission pass. Object files carry
//! structural layouts and local closure ordinals, never these table indices.
use super::generator_closures::is_open;
use super::*;

struct Pool<T> {
    values: Vec<T>,
    indices: HashMap<T, u32>,
}

impl<T> Default for Pool<T> {
    fn default() -> Self {
        Self {
            values: Vec::new(),
            indices: HashMap::default(),
        }
    }
}

impl<T: Clone + Eq + std::hash::Hash> Pool<T> {
    fn intern(&mut self, value: T) -> u32 {
        *self.indices.entry(value.clone()).or_insert_with(|| {
            let id = u32::try_from(self.values.len()).expect("native type table overflow");
            self.values.push(value);
            id
        })
    }
}

#[derive(Default)]
pub(super) struct TypeTables {
    elements: RefCell<Pool<ValueType>>,
    sets: RefCell<Pool<Rc<[u32]>>>,
}

impl TypeTables {
    fn other_elem(&self, ty: ValueType) -> ListElem {
        ListElem::Other(self.elements.borrow_mut().intern(ty))
    }

    pub(super) fn closure_set(&self, mut ids: Vec<u32>) -> ClosureSet {
        ids.sort_unstable();
        ids.dedup();
        ClosureSet(self.sets.borrow_mut().intern(ids.into()))
    }

    pub(super) fn members(&self, set: ClosureSet) -> Rc<[u32]> {
        Rc::clone(&self.sets.borrow().values[set.0 as usize])
    }

    pub(super) fn single(&self, ty: ValueType) -> Option<u32> {
        let ValueType::Closure(set) = ty else {
            return None;
        };
        match self.members(set).as_ref() {
            [id] => Some(*id),
            _ => None,
        }
    }
    /// Whether every value of the type has a text `emit_value_to_str` can build.
    pub(super) fn is_plain_text_type(&self, ty: ValueType) -> bool {
        match ty {
            ValueType::Int | ValueType::Double | ValueType::Bool | ValueType::Str => true,
            ValueType::Closure(_) => true,
            ValueType::EmptyList | ValueType::EmptySet | ValueType::EmptyMap => true,
            ValueType::List(elem) | ValueType::Set(elem) => matches!(
                self.elem_value_type(elem),
                ValueType::Int | ValueType::Double | ValueType::Bool | ValueType::Str
            ),
            _ => false,
        }
    }

    /// Merge the types of two branches of an `if` expression: a diverging
    /// branch adopts the other branch's type, and an empty-list branch
    /// adopts the other branch's list type.
    pub(super) fn merge_branch_types(
        &self,
        then_ty: ValueType,
        else_ty: ValueType,
    ) -> Option<ValueType> {
        match (then_ty, else_ty) {
            (ValueType::Never, other) | (other, ValueType::Never) => Some(other),
            // `null` joined with a value. `emit_join` boxes the value, so it is
            // one word either way.
            (ValueType::Null, other) | (other, ValueType::Null)
                if self.nullable_elem(other).is_some() =>
            {
                self.nullable_elem(other).map(|x| self.nullable(x))
            }
            (ValueType::Nullable(elem), other) | (other, ValueType::Nullable(elem))
                if self.nullable_elem(other) == Some(elem) =>
            {
                Some(ValueType::Nullable(elem))
            }
            (ValueType::EmptyList, other @ ValueType::List(_))
            | (other @ ValueType::List(_), ValueType::EmptyList) => Some(other),
            (ValueType::EmptySet, other @ ValueType::Set(_))
            | (other @ ValueType::Set(_), ValueType::EmptySet) => Some(other),
            (ValueType::EmptyMap, other @ ValueType::Map(..))
            | (other @ ValueType::Map(..), ValueType::EmptyMap) => Some(other),
            (ValueType::Closure(left), ValueType::Closure(right)) => {
                Some(ValueType::Closure(self.merge_closure_sets(left, right)))
            }
            (left, right) if left == right => Some(left),
            _ => None,
        }
    }

    /// Whether a value of type `from` kept in a field or as an element is the same
    /// word that one of type `to` is.
    pub(super) fn is_kept_alike(&self, from: ValueType, to: ValueType) -> bool {
        let apart = |ty| matches!(ty, ValueType::Nullable(elem) if is_collection(self.elem_value_type(elem)));
        let either = |ty| matches!(ty, ValueType::Null | ValueType::Never);
        apart(from) == apart(to) || either(from) || either(to)
    }

    /// What a value of type `ty` is if it is not null.
    pub(super) fn without_null(&self, ty: ValueType) -> ValueType {
        match ty {
            ValueType::Nullable(elem) => self.elem_value_type(elem),
            _ => ty,
        }
    }

    fn is_subset(&self, actual: ClosureSet, expected: ClosureSet) -> bool {
        let sets = self.sets.borrow();
        let allowed = &sets.values[expected.0 as usize];
        sets.values[actual.0 as usize]
            .iter()
            .all(|id| allowed.contains(id))
    }

    /// Whether a value of type `actual` can flow into a slot of type
    /// `expected` (locals, arguments, returns): exact match, or the
    /// polymorphic empty list into any list slot.
    pub(super) fn assignable(&self, actual: ValueType, expected: ValueType) -> bool {
        actual == expected
        || matches!(
            (actual, expected),
            (ValueType::Closure(actual), ValueType::Closure(expected))
                if self.is_subset(actual, expected)
        )
        // `null` into any reference slot, including one that may hold nothing.
        || (actual == ValueType::Null && is_heap_pointer(expected))
        // A value that is *sometimes* null fits a slot of what it otherwise
        // is, for the same reason `null` itself does: `std.cli`'s `option`
        // answers a String or nothing, and its annotation says String.
        || matches!(actual, ValueType::Nullable(elem)
            if self.elem_value_type(elem) == expected && !is_collection(expected))
        || (actual == ValueType::EmptyList
            && matches!(expected, ValueType::List(_) | ValueType::EmptyList))
        || (actual == ValueType::EmptySet
            && matches!(expected, ValueType::Set(_) | ValueType::EmptySet))
        || (actual == ValueType::EmptyMap
            && matches!(expected, ValueType::Map(..) | ValueType::EmptyMap))
    }

    /// Whether a parameter of type `expected` may take an argument predicted to
    /// be `actual`. Only two different kinds of type rule each other out.
    pub(super) fn may_take(&self, expected: ValueType, actual: Option<ValueType>) -> bool {
        actual.is_none_or(|actual| {
            self.assignable(actual, expected)
                || std::mem::discriminant(&actual) == std::mem::discriminant(&expected)
                || matches!(actual, ValueType::Nullable(_) | ValueType::Never)
                || matches!(expected, ValueType::Nullable(_))
        })
    }

    /// What a lookup answers in a map of these values: one, or null.
    pub(super) fn nullable(&self, elem: ListElem) -> ValueType {
        match self.elem_value_type(elem) {
            ty @ (ValueType::Null | ValueType::Nullable(_)) => ty,
            _ => ValueType::Nullable(elem),
        }
    }

    pub(super) fn type_display_name(&self, ty: ValueType) -> String {
        match ty {
            ValueType::Int => "Int".to_string(),
            ValueType::Double => "Double".to_string(),
            ValueType::Packed(packed) => packed.written().to_string(),
            ValueType::Bool => "Boolean".to_string(),
            ValueType::Str => "String".to_string(),
            ValueType::Unit => "Unit".to_string(),
            ValueType::Null => "null".to_string(),
            ValueType::Never => "a diverging expression".to_string(),
            ValueType::Ptr => "a heap value".to_string(),
            ValueType::Closure(_) => "a function".to_string(),
            ValueType::Record(_) => "a record".to_string(),
            ValueType::Enum(_) => "an enum".to_string(),
            ValueType::EmptyList => "List".to_string(),
            ValueType::EmptySet => "Set".to_string(),
            ValueType::EmptyMap => "Map".to_string(),
            ValueType::List(elem) => format!("List<{}>", self.elem_display_name(elem)),
            ValueType::Set(elem) => format!("Set<{}>", self.elem_display_name(elem)),
            ValueType::Map(key, value) => format!(
                "Map<{}, {}>",
                self.elem_display_name(key),
                self.elem_display_name(value)
            ),
            ValueType::Nullable(elem) => format!("a nullable {}", self.elem_display_name(elem)),
        }
    }

    /// The same for an element type.
    pub(super) fn elem_display_name(&self, elem: ListElem) -> String {
        match elem {
            ListElem::Nested { .. } => elem
                .nested_inner()
                .map(|inner| format!("List<{}>", self.elem_display_name(inner)))
                .unwrap_or_else(|| "List".to_string()),
            other => self.type_display_name(self.elem_value_type(other)),
        }
    }

    pub(super) fn elem_value_type(&self, elem: ListElem) -> ValueType {
        match elem {
            ListElem::Int => ValueType::Int,
            ListElem::Double => ValueType::Double,
            ListElem::Bool => ValueType::Bool,
            ListElem::Str => ValueType::Str,
            ListElem::Enum(shape) => ValueType::Enum(shape),
            ListElem::Record(index) => ValueType::Record(index),
            ListElem::Map(key, value) => ValueType::Map(key.as_elem(), value.as_elem()),
            ListElem::Other(id) => self.elements.borrow().values[id as usize],
            ListElem::Nested { .. } => ValueType::List(
                elem.nested_inner()
                    .expect("a nested element is a list of its inner element"),
            ),
        }
    }

    /// The type a field with this annotation has for a value of type `ty`: one that
    /// may be null by its declaration is kept like that, whatever is in it.
    pub(super) fn kept_in_field(&self, ty: ValueType, annotation: &str) -> ValueType {
        match klassic_types::nullable_annotation(annotation.trim()) {
            Some(_) => self.nullable_elem(ty).map_or(ty, |x| self.nullable(x)),
            None => ty,
        }
    }

    /// The type a parameter has for an argument of type `ty`: one whose annotation
    /// is a type without `?` is there, whatever could have been null on the way.
    pub(super) fn parameter_type(
        &self,
        ty: ValueType,
        annotation: Option<&Option<String>>,
    ) -> ValueType {
        let names_a_type = annotation.and_then(Option::as_ref).is_some_and(|text| {
            let text = text.trim();
            !text.ends_with('?')
                && text.starts_with(|first: char| first == '#' || first.is_uppercase())
        });
        if names_a_type {
            self.without_null(ty)
        } else {
            ty
        }
    }

    /// The value a nullable join carries, if this type can be one half of one.
    /// A nullable is already that join; anything a list can hold can become one.
    pub(super) fn nullable_elem(&self, ty: ValueType) -> Option<ListElem> {
        match ty {
            ValueType::Nullable(elem) => Some(elem),
            other => self.list_elem_of(other),
        }
    }

    /// How a map keeps a key of type `ty`, or a set an element: `null` is neither,
    /// so one that may be null is checked on the way in.
    pub(super) fn key_elem_of(&self, ty: ValueType) -> Option<ListElem> {
        self.list_elem_of(match ty {
            ValueType::Nullable(elem) => self.elem_value_type(elem),
            _ => ty,
        })
    }

    pub(super) fn list_elem_of(&self, ty: ValueType) -> Option<ListElem> {
        match ty {
            ValueType::Int => Some(ListElem::Int),
            ValueType::Double => Some(ListElem::Double),
            ValueType::Bool => Some(ListElem::Bool),
            ValueType::Str => Some(ListElem::Str),
            ValueType::Enum(shape) => Some(ListElem::Enum(shape)),
            ValueType::Record(index) => Some(ListElem::Record(index)),
            ValueType::Map(key, value) => Some(match (key.as_scalar(), value.as_scalar()) {
                (Some(key), Some(value)) => ListElem::Map(key, value),
                _ => self.other_elem(ty),
            }),
            // A list of lists: one more level over whatever the inner list holds.
            ValueType::List(inner) => Some(match (inner.as_scalar(), inner) {
                (Some(base), _) => ListElem::Nested { depth: 1, base },
                (None, ListElem::Nested { depth, base }) => ListElem::Nested {
                    depth: depth + 1,
                    base,
                },
                _ => self.other_elem(ty),
            }),
            ValueType::Set(_)
            | ValueType::Closure(_)
            | ValueType::Nullable(_)
            | ValueType::EmptyList
            | ValueType::EmptySet
            | ValueType::EmptyMap
            | ValueType::Null
            | ValueType::Unit => Some(self.other_elem(ty)),
            _ => None,
        }
    }

    /// How an array that a call makes keeps elements of type `ty`: the lowering of
    /// the numeric types adds an argument that says it where the type does not.
    pub(super) fn kept_as(&self, ty: ValueType, kept: &[Expr]) -> ValueType {
        match kept {
            [Expr::String { value, .. }] if value == klassic_types::numeric::MAY_BE_NULL => {
                self.nullable_elem(ty).map_or(ty, |x| self.nullable(x))
            }
            [Expr::String { value, .. }] => Packed::named(value).map_or(ty, ValueType::Packed),
            _ => ty,
        }
    }

    pub(super) fn merge_closure_sets(&self, left: ClosureSet, right: ClosureSet) -> ClosureSet {
        let l = self.members(left);
        let r = self.members(right);
        if r.iter().all(|id| l.contains(id)) || l.iter().any(|id| is_open(*id)) {
            return left;
        }
        if r.iter().any(|id| is_open(*id)) {
            return right;
        }
        self.closure_set(l.iter().chain(r.iter()).copied().collect())
    }

    /// The functions a value can be, also when it may be null.
    pub(super) fn functions_of(&self, ty: ValueType) -> Option<ClosureSet> {
        match ty {
            ValueType::Closure(set) => Some(set),
            ValueType::Nullable(elem) => self.functions_of(self.elem_value_type(elem)),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn closure_sets_are_canonical_and_released_with_the_emitter() {
        fn copy<T: Copy>() {}
        copy::<ValueType>();
        copy::<ListElem>();
        let weak = {
            let types = TypeTables::default();
            let set = types.closure_set(vec![5, 2, 5]);
            assert_eq!(set, types.closure_set(vec![2, 5]));
            assert_eq!(types.members(set).as_ref(), &[2, 5]);
            let one = types.closure_set(vec![5]);
            assert_eq!(types.merge_closure_sets(one, set), set);
            assert_eq!(types.sets.borrow().values.len(), 2);
            Rc::downgrade(&types.members(set))
        };
        assert!(weak.upgrade().is_none());
    }

    #[test]
    fn nested_elements_are_interned_and_resolved_in_their_own_pass() {
        let types = TypeTables::default();
        let callback = ValueType::Closure(types.closure_set(vec![3]));
        let element = types.list_elem_of(callback).unwrap();
        let list = ValueType::List(element);
        let nested = types.list_elem_of(list).unwrap();
        assert!(matches!(nested, ListElem::Other(_)));
        assert_eq!(types.list_elem_of(list), Some(nested));
        assert_eq!(types.elem_value_type(nested), list);
        assert_eq!(types.elem_value_type(element), callback);
        assert_eq!(types.elements.borrow().values.len(), 2);
        assert!(TypeTables::default().elements.borrow().values.is_empty());
    }
}

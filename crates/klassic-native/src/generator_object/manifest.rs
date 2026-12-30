//! Native object dependencies observed while lowering a checked definition.
//! The static ABI key selects a candidate. This directory then binds any
//! additional symbols, including declarations discovered by return prediction,
//! and restores their source sections before deserializing debug information.
use super::super::Hidden;
use super::{Body, Emitter, Expr, Layouts, Machine, Span, ValueType, with_span_sections};
use std::collections::BTreeMap;

#[derive(serde::Serialize, serde::Deserialize)]
enum Origin {
    Definition {
        symbol: String,
        template: bool,
        stamp: u128,
    },
    Module {
        name: String,
        coordinates: u128,
    },
}

#[derive(serde::Serialize, serde::Deserialize)]
struct Section {
    origin: usize,
    offset: usize,
    size: usize,
}

#[derive(Default, serde::Serialize, serde::Deserialize)]
pub(super) struct Manifest {
    origins: Vec<Origin>,
    sections: Vec<Section>,
    // Named functions and templates referenced after ABI selection.
    symbols: BTreeMap<String, u128>,
    // Signature dependencies for inferred template results. These are
    // checked before linking and never allocate a function label.
    pub(super) inference: BTreeMap<String, u128>,
}

#[derive(Default)]
pub(super) struct Resolved {
    pub(super) calls: Vec<(usize, Vec<Hidden>)>,
    pub(super) templates: BTreeMap<String, Vec<Hidden>>,
}

fn stamp(value: &impl serde::Serialize) -> Option<u128> {
    Some(xxhash_rust::xxh3::xxh3_128(
        &postcard::to_allocvec(value).ok()?,
    ))
}

fn code_stamp(body: &Expr) -> Option<u128> {
    // Inference can follow a simplified call into a lambda from a
    // different declaration. Normalize the same sections as tree_key.
    klassic_span::record_span_sections(&[body.span()], || stamp(body)).0
}

fn inside(outer: Span, inner: Span) -> bool {
    outer.start <= inner.start && inner.start <= inner.end && inner.end <= outer.end
}

impl<M: Machine> Emitter<M> {
    // Only named definitions can be used as origins. A specialization
    // and its clone have the same template, but different link-local IDs.
    fn origin_of(&self, span: Span) -> Option<(Origin, Span)> {
        let concrete = self
            .functions
            .iter()
            .filter(|(name, _)| !name.contains('#') && !name.starts_with('$'))
            .map(|(name, info)| (name, false, info.body.as_ref()));
        let templates = self
            .generic_functions
            .iter()
            .filter(|info| !info.name.starts_with('$'))
            .map(|info| (&info.name, true, info.body.as_ref()));
        let Some((name, template, code)) = concrete
            .chain(templates)
            .filter(|(_, _, code)| inside(code.span(), span))
            .min_by_key(|(name, template, code)| {
                (
                    code.span().end - code.span().start,
                    *template,
                    name.as_str(),
                )
            })
        else {
            // A top-level initializer can supply a lambda or default
            // argument. Its range belongs to a module, with no parent
            // function. Retain the layout of the source map only.
            let view = self.source.user_view.as_ref()?;
            let (file, _) = view.origin(span.start)?;
            let (base, text) = view.module_space(file.name())?;
            let outer = Span::new(base, base.checked_add(text.len())?);
            if !inside(outer, span) {
                return None;
            }
            let coordinates = stamp(&crate::library::coordinates(text))?;
            return Some((
                Origin::Module {
                    name: file.name().to_owned(),
                    coordinates,
                },
                outer,
            ));
        };
        let origin = Origin::Definition {
            symbol: name.clone(),
            template,
            stamp: code_stamp(code)?,
        };
        Some((origin, code.span()))
    }

    fn bind_origin(&self, origin: &Origin) -> Option<Span> {
        let (name, template, expected) = match origin {
            Origin::Definition {
                symbol,
                template,
                stamp,
            } => (symbol.as_str(), *template, *stamp),
            Origin::Module { name, coordinates } => {
                let (base, text) = self.source.user_view.as_ref()?.module_space(name)?;
                if stamp(&crate::library::coordinates(text))? != *coordinates {
                    return None;
                }
                return Some(Span::new(base, base.checked_add(text.len())?));
            }
        };
        let code = if template {
            let mut choices = self.generic_functions.with(name);
            let body = choices.next()?.body.as_ref();
            if choices.next().is_some() {
                return None;
            }
            body
        } else {
            let mut choices = self.functions.with(name);
            let body = choices.next()?.1.body.as_ref();
            if choices.next().is_some() {
                return None;
            }
            body
        };
        (code_stamp(code)? == expected).then(|| code.span())
    }

    pub(super) fn pack_native(
        &self,
        mut manifest: Manifest,
        ranges: Vec<Span>,
        bytes: Vec<u8>,
    ) -> Option<Vec<u8>> {
        let mut origins = Vec::new();
        for range in ranges {
            let origin = match origins.iter().position(|&r| inside(r, range)) {
                Some(i) => i,
                None => {
                    let (entry, outer) = self.origin_of(range)?;
                    if self.bind_origin(&entry)? != outer {
                        return None;
                    }
                    manifest.origins.push(entry);
                    origins.push(outer);
                    origins.len() - 1
                }
            };
            manifest.sections.push(Section {
                origin,
                offset: range.start - origins[origin].start,
                size: range.end - range.start,
            });
        }
        let mut record = postcard::to_allocvec(&manifest).ok()?;
        record.extend_from_slice(&bytes);
        Some(record)
    }

    pub(super) fn unpack_native(
        &self,
        sections: &[Span],
        bytes: &[u8],
        captures: &BTreeMap<String, (ValueType, bool)>,
    ) -> Option<(Body, Resolved)> {
        let (manifest, bytes) = postcard::take_from_bytes::<Manifest>(bytes).ok()?;
        let (stamps, resolved) = self.bind_symbols(manifest.symbols.keys(), captures)?;
        if stamps != manifest.symbols {
            return None;
        }
        let origins = manifest
            .origins
            .iter()
            .map(|entry| self.bind_origin(entry))
            .collect::<Option<Vec<_>>>()?;
        let mut ranges = sections.to_vec();
        for section in manifest.sections {
            let outer = *origins.get(section.origin)?;
            let start = outer.start.checked_add(section.offset)?;
            let range = Span::new(start, start.checked_add(section.size)?);
            if !inside(outer, range) {
                return None;
            }
            ranges.push(range);
        }
        let body = with_span_sections(&ranges, || postcard::from_bytes(bytes)).ok()?;
        if self.inference_inputs(&body, captures)? != manifest.inference {
            return None;
        }
        Some((body, resolved))
    }

    // Follow result dependencies only through templates without a closed
    // return convention. A recursive component is visited once. A concrete
    // function contributes its ABI, including layouts and hidden arguments.
    pub(super) fn inference_inputs(
        &self,
        body: &Body,
        captures: &BTreeMap<String, (ValueType, bool)>,
    ) -> Option<BTreeMap<String, u128>> {
        let mut pending: Vec<_> = body
            .templates
            .iter()
            .filter_map(|request| match request {
                super::Request::Generic(t) if t.inferred => Some(t.name.clone()),
                _ => None,
            })
            .collect();
        if pending.is_empty() {
            return Some(BTreeMap::new());
        }
        let mut reached = std::collections::BTreeSet::new();
        while let Some(name) = pending.pop() {
            if !reached.insert(name.clone()) {
                continue;
            }
            if let Some(g) = self.generic_functions.with(name.as_str()).next()
                && self.template_result(g).is_none()
            {
                for read in crate::expr_walk::free_names(&g.body) {
                    if !g.params.contains(&read)
                        && (self.generic_functions.has(read.as_str())
                            || self.functions.has(read.as_str()))
                    {
                        pending.push(read);
                    }
                }
            }
        }
        self.bind_symbols(&reached, captures)
            .map(|(stamps, _)| stamps)
    }

    pub(super) fn bind_symbols<'b>(
        &self,
        names: impl IntoIterator<Item = &'b String>,
        captures: &BTreeMap<String, (ValueType, bool)>,
    ) -> Option<(BTreeMap<String, u128>, Resolved)> {
        let mut symbols = BTreeMap::new();
        let mut resolved = Resolved::default();
        for name in names {
            let mut graph = Layouts::default();
            let mut templates = self.generic_functions.with(name.as_str());
            let mut functions = self.functions.places(name.as_str());
            let value = match (templates.next(), functions.next()) {
                (Some(g), None) if templates.next().is_none() => {
                    let (convention, hidden) =
                        self.hidden_convention(&g.params, &g.body, captures, &mut graph)?;
                    let ret = match self.template_result(g) {
                        Some(ty) => Some(self.object_abi(ty, &mut graph)?),
                        None => None,
                    };
                    resolved.templates.insert(name.clone(), hidden);
                    let code = if ret.is_none()
                        || self.writes_out && self.is_worth_writing_out(name, &g.body)
                    {
                        Some(code_stamp(&g.body)?)
                    } else {
                        None
                    };
                    stamp(&(
                        true,
                        &g.param_annotations,
                        &g.return_annotation,
                        convention,
                        ret,
                        graph.graphs,
                        code,
                    ))?
                }
                (None, Some(id)) if functions.next().is_none() => {
                    let f = &self.functions[id].1;
                    if !f.lambda_params.is_empty()
                        || !f.dict_params.is_empty()
                        || !f.capture_params.is_empty()
                    {
                        return None;
                    }
                    let params = f.params.iter().map(|(p, _)| p.clone()).collect::<Vec<_>>();
                    let (convention, hidden) =
                        self.hidden_convention(&params, &f.body, captures, &mut graph)?;
                    let args = f
                        .params
                        .iter()
                        .map(|(_, ty)| self.object_abi(*ty, &mut graph))
                        .collect::<Option<Vec<_>>>()?;
                    let ret = self.object_abi(f.ret, &mut graph)?;
                    let code = if self.writes_out
                        && self.is_worth_writing_out(name, &f.body)
                        && super::super::generator_inline::size(&f.body)
                            <= super::super::generator_inline::LARGEST
                    {
                        Some(code_stamp(&f.body)?)
                    } else {
                        None
                    };
                    resolved.calls.push((id, hidden));
                    stamp(&(false, params, args, convention, ret, graph.graphs, code))?
                }
                _ => return None,
            };
            symbols.insert(name.clone(), value);
        }
        Some((symbols, resolved))
    }
}

impl Manifest {
    pub(super) fn with_symbols(symbols: BTreeMap<String, u128>) -> Self {
        Self {
            symbols,
            ..Self::default()
        }
    }
}

// An image patch cannot change a referenced symbol or a source section.
pub(super) fn standalone(bytes: &[u8]) -> Option<&[u8]> {
    let (manifest, payload) = postcard::take_from_bytes::<Manifest>(bytes).ok()?;
    (manifest.inference.is_empty()
        && manifest.sections.is_empty()
        && manifest.symbols.is_empty()
        && manifest.origins.is_empty())
    .then_some(payload)
}

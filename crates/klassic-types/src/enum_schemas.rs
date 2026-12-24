//! The enums a checker knows, by name and by the names of their variants.

use klassic_span::collections::HashMap;
use std::ops::Deref;

use super::EnumSchema;

#[derive(Clone, Debug, Default)]
pub(super) struct EnumSchemas {
    pub(super) by_name: HashMap<String, EnumSchema>,
    /// The enums that were declared with a variant of a name. One of them may
    /// have been declared again without it since.
    with_variant: HashMap<String, Vec<String>>,
}

impl EnumSchemas {
    pub(super) fn insert(&mut self, name: String, schema: EnumSchema) {
        for (variant, _) in &schema.variants {
            let enums = self.with_variant.entry(variant.clone()).or_default();
            if !enums.contains(&name) {
                enums.push(name.clone());
            }
        }
        self.by_name.insert(name, schema);
    }

    pub(super) fn extend(&mut self, schemas: HashMap<String, EnumSchema>) {
        for (name, schema) in schemas {
            self.insert(name, schema);
        }
    }

    /// The enum declared last among those with a variant of this name.
    pub(super) fn latest_with(&self, variant: &str) -> Option<&str> {
        self.with_variant
            .get(variant)?
            .iter()
            .filter(|name| {
                let variants = &self.by_name[*name].variants;
                variants.iter().any(|(name, _)| name == variant)
            })
            .max_by_key(|name| self.by_name[*name].declared_at)
            .map(String::as_str)
    }
}

impl Deref for EnumSchemas {
    type Target = HashMap<String, EnumSchema>;

    fn deref(&self) -> &Self::Target {
        &self.by_name
    }
}

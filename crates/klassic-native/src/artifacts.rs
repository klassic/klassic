//! Module artifacts. Cache IO belongs to the driver. The syntax layer uses
//! offsets relative to the module, including spans in nested type annotations.
use super::interface::Interface;
use klassic_span::{Diagnostic, SourceFile, with_span_base};
use klassic_syntax::{Expr, parse_source_at};
use std::sync::Arc;

pub use klassic_syntax::ModuleStore;

#[derive(Clone, Copy, Default)]
pub struct BuildSession<'a> {
    pub store: Option<&'a dyn ModuleStore>,
    pub publication: Option<&'a crate::library::Publication>,
    pub jobs: Option<usize>,
    pub explain: bool,
    pub timings: bool,
    /// A relink request only needs closed machine objects, not another
    /// runtime, executable container or load address.
    pub objects_only: bool,
    pub wasm: Option<super::WasmTarget>,
}

impl BuildSession<'_> {
    /// A patch has an existing image to compare against. Published modules
    /// need both draft and final code for the eventual client's root pass.
    pub(crate) fn replacing_body(self) -> bool {
        self.objects_only && self.store.is_some_and(|s| s.publishing().is_none())
    }

    pub(crate) fn measure(self, phase: &str, start: std::time::Instant) -> std::time::Instant {
        let now = std::time::Instant::now();
        if self.timings {
            klassic_syntax::build_log!(
                "{phase}: {:.3} ms",
                now.duration_since(start).as_secs_f64() * 1000.0
            );
        }
        now
    }
    pub(crate) fn parse(
        self,
        file: &SourceFile,
        base: usize,
        path: &str,
    ) -> (Result<Expr, Diagnostic>, Option<Arc<Interface>>, bool) {
        let Some(store) = self.store else {
            return (parse_source_at(file, base), None, false);
        };
        if let Some(ir) = store.module_ir(path) {
            match postcard::take_from_bytes::<Interface>(ir) {
                Ok((api, body))
                    if api.version == crate::interface::Interface::VERSION && api.path == path =>
                {
                    let tree = with_span_base(base, || postcard::from_bytes(body)).map_err(|_| {
                        Diagnostic::compile(
                            klassic_span::Span::new(base, base),
                            format!("invalid compiled body for {path}"),
                        )
                    });
                    // Validate consistency once, when the body is first
                    // decoded at its final source base.
                    let tree = tree.and_then(|tree| {
                        if api != Interface::from_module(path, &tree) {
                            return Err(Diagnostic::compile(
                                klassic_span::Span::new(base, base),
                                format!("inconsistent module interface for {path}"),
                            ));
                        }
                        Ok(tree)
                    });
                    return (tree, Some(Arc::new(api)), true);
                }
                _ => {
                    return (
                        Err(Diagnostic::compile(
                            klassic_span::Span::new(base, base),
                            format!("invalid compiled interface for {path}"),
                        )),
                        None,
                        false,
                    );
                }
            }
        }
        let kind = if file.name().starts_with("<stdlib ") {
            "std-module-2"
        } else {
            "module-2"
        };
        let mut key = path.as_bytes().to_vec();
        key.push(0);
        key.extend_from_slice(file.text().as_bytes());
        if let Some(bytes) = store.read(kind, &key)
            && let Ok((api, body)) = postcard::take_from_bytes::<Interface>(&bytes)
            && api.version == crate::interface::Interface::VERSION
            && api.path == path
            && let Ok(tree) = with_span_base(base, || postcard::from_bytes(body))
        {
            return (Ok(tree), Some(Arc::new(api)), true);
        }
        let tree = match parse_source_at(file, base) {
            Ok(tree) => tree,
            Err(error) => return (Err(error), None, false),
        };
        let api = Interface::from_module(path, &tree);
        if let Ok(mut bytes) = postcard::to_allocvec(&api)
            && let Ok(body) = with_span_base(base, || postcard::to_allocvec(&tree))
        {
            bytes.extend(body);
            store.write(kind, &key, &bytes);
        }
        (Ok(tree), Some(Arc::new(api)), false)
    }
    /// Keep the last public surface under the module identity as well as
    /// in the content-addressed syntax entry. This is explanatory only.
    /// Code reuse still has to validate the complete body and ABI keys.
    pub(crate) fn record_interface(self, api: &Interface, syntax_hit: bool) {
        let Some(store) = self.store else { return };
        let key = api.path.as_bytes();
        let previous = store.read("surface-1", key);
        if syntax_hit && previous.is_some() {
            return;
        }
        if self.explain && !syntax_hit {
            let old = previous
                .as_deref()
                .and_then(|bytes| postcard::from_bytes::<Interface>(bytes).ok());
            let reason = old
                .as_ref()
                .map_or("no previous interface", |old| api.change_from(old));
            klassic_syntax::build_log!("interface {}: {reason}", api.path);
        }
        if let Ok(bytes) = postcard::to_allocvec(api) {
            store.write("surface-1", key, &bytes);
        }
    }

    pub(crate) fn report(self, path: &str, hit: bool) {
        if self.explain {
            let action = if self.store.is_some_and(|s| s.module_ir(path).is_some()) {
                "load module"
            } else if hit {
                "reuse syntax"
            } else {
                "parse"
            };
            klassic_syntax::build_log!("{action} {path}");
        }
    }
}

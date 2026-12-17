pub use tsq_runner::*;

#[cfg(feature = "hyperast")]
pub mod hyperast_cursor;
#[cfg(feature = "hyperast")]
pub mod hyperast_opt;
#[cfg(feature = "hyperast")]
pub mod stepped_query;
#[cfg(feature = "hyperast")]
pub mod stepped_query_imm;
#[cfg(feature = "tsg")]
pub mod tsg;

#[cfg(feature = "hyperast")]
pub mod cursor_on_unbuild;

#[cfg(feature = "hyperast")]
pub use stepped_query_imm::ExtendingStringQuery;
#[cfg(feature = "hyperast")]
pub use stepped_query_imm::MyNodeErazing;
#[cfg(feature = "hyperast")]
pub use stepped_query_imm::QueryMatcher;

#[cfg(feature = "hyperast")]
mod precompute_pattern_predicate;
#[cfg(feature = "hyperast")]
pub use precompute_pattern_predicate::PreparedQuerying;
#[cfg(feature = "hyperast")]
mod graph_overlaying;
#[cfg(feature = "hyperast")]
pub use graph_overlaying::PreparedOverlay;

pub trait Opaque {
    fn type_id(&self) -> std::any::TypeId;
}

#[cfg(feature = "tsg")]
impl<G: 'static> Opaque for tree_sitter_graph::functions::Functions<G> {
    fn type_id(&self) -> std::any::TypeId {
        std::any::TypeId::of::<G>()
    }
}

#[cfg(feature = "tsg")]
pub type ImmGraph<HAST, Acc> =
    tree_sitter_graph::graph::Graph<crate::stepped_query_imm::Node<HAST, Acc>>;

#[derive(Clone)]
pub struct ErazedFcts {
    #[allow(dead_code)]
    erzd: std::sync::Arc<dyn Opaque + Send + Sync>,
}

impl ErazedFcts {
    #[cfg(feature = "tsg")]
    pub fn new<G: tree_sitter_graph::graph::WithSynNodes + 'static>(
        functions: tree_sitter_graph::functions::Functions<G>,
    ) -> ErazedFcts {
        Self {
            erzd: std::sync::Arc::new(functions),
        }
    }
    #[cfg(feature = "tsg")]
    pub fn downcast_fcts<G: tree_sitter_graph::graph::WithSynNodes>(
        &self,
    ) -> &tree_sitter_graph::functions::Functions<G> {
        // I tried other approaches but nothing worked,
        // we cannot afford to rebuild the set each call,
        // it cannot be passed easily as reference due to invariance over G (the fcts modify G)
        let functions = &*self.erzd;
        // SAFETY: assumes provided self.functions is the right one
        let functions: &tree_sitter_graph::functions::Functions<G> =
            unsafe { downcast_ref_unchecked(functions) };
        pub unsafe fn downcast_ref_unchecked<T>(s: &dyn crate::Opaque) -> &T {
            // SAFETY: caller guarantees that T is the correct type
            unsafe { &*(s as *const dyn crate::Opaque as *const T) }
        }
        functions
    }
}

/// Builds a [`Symbol`] from a HyperAST type.
#[cfg(feature = "hyperast")]
pub fn symbol_from_type<Ty: 'static + hyperast::types::HyperType>(ty: Ty) -> Symbol {
    use hyperast::types::LangRef;
    Symbol::from_u16(ty.get_lang().to_u16(ty))
}

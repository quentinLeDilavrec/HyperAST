//! Runtime defined entity for the `boxed_components` backend,
//! the counterpart of [`legion::dyn_builder`](crate::store::nodes::legion::dyn_builder).

use super::LangMark;
use super::boxing::ErasedMap;
use crate::store::nodes::{Compo, GatherAttrErazed};

#[derive(Default)]
pub struct EntityBuilder {
    map: ErasedMap,
}

pub struct BuiltEntity {
    map: ErasedMap,
}

impl std::fmt::Debug for BuiltEntity {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("BuiltEntity").finish_non_exhaustive()
    }
}

impl EntityBuilder {
    pub fn new() -> Self {
        Self::default()
    }

    /// adds a language marker to the subtree, needed to implement `PolyglotHolder`
    #[doc(hidden)]
    pub fn with_lang<L: 'static>(_l: L) -> Self {
        let mut s = Self::new();
        s.add(LangMark::of::<L>());
        s
    }

    /// See [`GatherAttrErazed::add`]
    pub fn add<T: Compo>(&mut self, component: T) -> &mut Self {
        self.map.insert(component);
        self
    }

    pub fn build(self) -> BuiltEntity {
        BuiltEntity { map: self.map }
    }
}

impl GatherAttrErazed for EntityBuilder {
    fn add<T: Compo>(&mut self, component: T) -> &mut Self {
        EntityBuilder::add(self, component)
    }
}

impl BuiltEntity {
    pub(super) fn into_map(self) -> ErasedMap {
        self.map
    }
}

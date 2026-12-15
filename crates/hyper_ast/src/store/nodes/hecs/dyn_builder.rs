//! Runtime defined entity for the `hecs` backend,
//! the counterpart of [`legion::dyn_builder`](crate::store::nodes::legion::dyn_builder).
//!
//! It is a thin wrapper around [`hecs::EntityBuilder`],
//! owning the collected components until the node is known to be new,
//! see [`NodeStore::insert_built_after_prepare`].
//!
//! [`NodeStore::insert_built_after_prepare`]: super::NodeStore::insert_built_after_prepare

use super::LangMark;
use crate::store::nodes::{Compo, GatherAttrErazed};

#[derive(Default)]
pub struct EntityBuilder {
    inner: hecs::EntityBuilder,
}

pub struct BuiltEntity {
    inner: hecs::EntityBuilder,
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
        self.inner.add(component);
        self
    }

    pub fn build(self) -> BuiltEntity {
        BuiltEntity { inner: self.inner }
    }
}

impl GatherAttrErazed for EntityBuilder {
    fn add<T: Compo>(&mut self, component: T) -> &mut Self {
        EntityBuilder::add(self, component)
    }
}

impl BuiltEntity {
    pub(super) fn spawn(mut self, world: &mut hecs::World) -> hecs::Entity {
        world.spawn(self.inner.build())
    }
}

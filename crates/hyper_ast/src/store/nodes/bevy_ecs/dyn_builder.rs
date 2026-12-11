//! Runtime defined entity for the `bevy_ecs` backend,
//! the counterpart of [`legion::dyn_builder`](crate::store::nodes::legion::dyn_builder).
//!
//! Components are collected as deferred insertions, and applied all at once
//! when the node is known to be new, see [`NodeStore::insert_built_after_prepare`].
//!
//! [`NodeStore::insert_built_after_prepare`]: super::NodeStore::insert_built_after_prepare

use bevy_ecs::world::EntityWorldMut;

use super::LangMark;
use crate::store::nodes::{Compo, GatherAttrErazed};

type Insertion = Box<dyn FnOnce(&mut EntityWorldMut<'_>) + Send + Sync>;

#[derive(Default)]
pub struct EntityBuilder {
    inserts: Vec<Insertion>,
}

pub struct BuiltEntity {
    inserts: Vec<Insertion>,
}

impl std::fmt::Debug for BuiltEntity {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("BuiltEntity")
            .field("components", &self.inserts.len())
            .finish()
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
    ///
    /// NOTE unlike legion, a component added twice is dropped and replaced
    /// only at application time, i.e. the last one wins.
    pub fn add<T: Compo>(&mut self, component: T) -> &mut Self {
        self.inserts.push(Box::new(move |e| {
            e.insert(component);
        }));
        self
    }

    pub fn build(self) -> BuiltEntity {
        BuiltEntity {
            inserts: self.inserts,
        }
    }
}

impl GatherAttrErazed for EntityBuilder {
    fn add<T: Compo>(&mut self, component: T) -> &mut Self {
        EntityBuilder::add(self, component)
    }
}

impl BuiltEntity {
    pub(super) fn apply(self, e: &mut EntityWorldMut<'_>) {
        for i in self.inserts {
            i(e)
        }
    }
}

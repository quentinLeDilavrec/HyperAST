//! Runtime defined entity for the `append_only` backend,
//! the counterpart of [`legion::dyn_builder`](crate::store::nodes::legion::dyn_builder).

use std::marker::PhantomData;

use super::LangMark;
use super::storage::{Policy, VecPolicy};
use super::world::{Item, World};
use crate::store::nodes::{Compo, GatherAttrErazed};

pub struct EntityBuilder<P = VecPolicy> {
    items: Vec<Item>,
    _p: PhantomData<P>,
}

impl<P> Default for EntityBuilder<P> {
    fn default() -> Self {
        Self {
            items: vec![],
            _p: PhantomData,
        }
    }
}

pub struct BuiltEntity {
    items: Vec<Item>,
}

impl std::fmt::Debug for BuiltEntity {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("BuiltEntity")
            .field("components", &self.items.len())
            .finish()
    }
}

impl<P: Policy> EntityBuilder<P> {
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
        self.items.push(Item::new::<P, T>(component));
        self
    }

    pub fn build(self) -> BuiltEntity {
        BuiltEntity { items: self.items }
    }
}

impl<P: Policy> GatherAttrErazed for EntityBuilder<P> {
    fn add<T: Compo>(&mut self, component: T) -> &mut Self {
        EntityBuilder::add(self, component)
    }
}

impl BuiltEntity {
    pub(super) fn spawn<P: Policy>(self, world: &mut World<P>) -> super::AppendId {
        world.spawn(self.items)
    }
}

//! Runtime defined entity for the `append_only` backend,
//! the counterpart of [`legion::dyn_builder`](crate::store::nodes::legion::dyn_builder).

use super::LangMark;
use super::world::{Item, World, new_column};
use crate::store::nodes::{Compo, GatherAttrErazed};

#[derive(Default)]
pub struct EntityBuilder {
    items: Vec<Item>,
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
        self.items.push(Item {
            ty: std::any::TypeId::of::<T>(),
            value: Box::new(component),
            new_column: new_column::<T>,
        });
        self
    }

    pub fn build(self) -> BuiltEntity {
        BuiltEntity { items: self.items }
    }
}

impl GatherAttrErazed for EntityBuilder {
    fn add<T: Compo>(&mut self, component: T) -> &mut Self {
        EntityBuilder::add(self, component)
    }
}

impl BuiltEntity {
    pub(super) fn spawn(self, world: &mut World) -> super::AppendId {
        world.spawn(self.items)
    }
}

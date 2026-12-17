//! Runtime defined entity for the `append_only` backend,
//! the counterpart of [`legion::dyn_builder`](crate::store::nodes::legion::dyn_builder).
//!
//! The components are written one after the other in a single byte arena,
//! there is no allocation per component.

use std::marker::PhantomData;

use super::LangMark;
use super::storage::{Policy, VecPolicy};
use super::world::{Item, World};
use crate::store::nodes::{Compo, GatherAttrErazed};

/// The components added so far, they are owned by this struct until they are moved out by `spawn`.
#[derive(Default)]
struct Raw {
    items: Vec<Item>,
    /// values are written unaligned
    arena: Vec<u8>,
}

impl Drop for Raw {
    fn drop(&mut self) {
        for i in &self.items {
            // SAFETY: items still here have not been moved out
            unsafe { (i.drop_value)(self.arena.as_ptr().add(i.offset)) }
        }
    }
}

pub struct EntityBuilder<P = VecPolicy> {
    raw: Raw,
    _p: PhantomData<P>,
}

impl<P> Default for EntityBuilder<P> {
    fn default() -> Self {
        Self {
            raw: Raw::default(),
            _p: PhantomData,
        }
    }
}

pub struct BuiltEntity {
    raw: Raw,
}

impl std::fmt::Debug for BuiltEntity {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("BuiltEntity")
            .field("components", &self.raw.items.len())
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
        let raw = &mut self.raw;
        let offset = raw.arena.len();
        let size = std::mem::size_of::<T>();
        raw.arena.reserve(size);
        // SAFETY: there is room for `size` more bytes, and the value is owned by the arena from now on
        unsafe {
            raw.arena
                .as_mut_ptr()
                .add(offset)
                .cast::<T>()
                .write_unaligned(component);
            raw.arena.set_len(offset + size);
        }
        raw.items.push(Item::new::<P, T>(offset));
        self
    }

    pub fn build(self) -> BuiltEntity {
        BuiltEntity { raw: self.raw }
    }
}

impl<P: Policy> GatherAttrErazed for EntityBuilder<P> {
    fn add<T: Compo>(&mut self, component: T) -> &mut Self {
        EntityBuilder::add(self, component)
    }
}

impl BuiltEntity {
    pub(super) fn spawn<P: Policy>(mut self, world: &mut World<P>) -> super::AppendId {
        let raw = &mut self.raw;
        // SAFETY: every item was written by `add`, and spawn empties `items`
        unsafe { world.spawn(&mut raw.items, &raw.arena) }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::store::nodes::compo::CS;
    use std::sync::Arc;

    fn cs(a: &Arc<u8>) -> CS<Arc<u8>> {
        CS(vec![a.clone()].into_boxed_slice())
    }

    #[test]
    fn dropping_an_unspawned_builder_drops_its_components() {
        let a = Arc::new(1u8);
        let mut b = EntityBuilder::<VecPolicy>::new();
        b.add(cs(&a)).add(crate::store::nodes::compo::Size(7));
        assert_eq!(Arc::strong_count(&a), 2);
        drop(b);
        assert_eq!(Arc::strong_count(&a), 1);
    }

    #[test]
    fn spawn_moves_the_values_and_replaces_duplicates_once() {
        let a = Arc::new(1u8);
        let mut world = World::<VecPolicy>::default();
        let mut b = EntityBuilder::<VecPolicy>::new();
        b.add(cs(&a)).add(cs(&a)).add(cs(&a));
        assert_eq!(Arc::strong_count(&a), 4);
        let id = b.build().spawn(&mut world);
        // only the last one is kept
        assert_eq!(Arc::strong_count(&a), 2);
        let e = world.entry(id).unwrap();
        assert!(e.get::<CS<Arc<u8>>>().is_some());
        drop(world);
        assert_eq!(Arc::strong_count(&a), 1);
    }
}

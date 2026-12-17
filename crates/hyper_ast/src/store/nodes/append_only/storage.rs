//! How the components of one type are stored, see [`Policy`].
use crate::store::nodes::Compo;

/// The components of a type, for all the archetypes that have it.
pub trait Col<T>: Default + Send + Sync + 'static {
    /// Called once per archetype having the type, before the first [`Col::push`]
    fn add_archetype(&mut self, archetype: u32);
    /// Appends at the end of the archetype
    fn push(&mut self, archetype: u32, value: T);
    fn get(&self, archetype: u32, index: u32) -> Option<&T>;
}

/// Picks the column type of each component type.
pub trait Policy: 'static + Send + Sync {
    type Col<T: Compo>: Col<T>;
    const NAME: &'static str;
}

/// A `Vec` per archetype.
pub struct VecPolicy;

pub struct VecCol<T>(Vec<Vec<T>>);

impl<T> Default for VecCol<T> {
    fn default() -> Self {
        Self(Vec::new())
    }
}

impl<T: Compo> Col<T> for VecCol<T> {
    fn add_archetype(&mut self, archetype: u32) {
        if self.0.len() <= archetype as usize {
            self.0.resize_with(archetype as usize + 1, Vec::new);
        }
    }
    fn push(&mut self, archetype: u32, value: T) {
        self.0[archetype as usize].push(value)
    }
    #[inline]
    fn get(&self, archetype: u32, index: u32) -> Option<&T> {
        self.0.get(archetype as usize)?.get(index as usize)
    }
}

impl Policy for VecPolicy {
    type Col<T: Compo> = VecCol<T>;
    const NAME: &'static str = "vec";
}

#[cfg(feature = "legion")]
pub use legion_storages::*;

/// The storages of `legion`'s `internals`, through `ComponentStorage`.
#[cfg(feature = "legion")]
mod legion_storages {
    use super::*;
    use legion::internals::storage::archetype::ArchetypeIndex;
    use legion::internals::storage::component_packed::PackedStorage;
    use legion::internals::storage::interleaved::InterleavedStorage;
    use legion::internals::storage::packed::PlainStorage;
    use legion::internals::storage::{ComponentStorage, UnknownComponentStorage};

    pub struct Legion<S>(S);

    impl<S: Default> Default for Legion<S> {
        fn default() -> Self {
            Self(S::default())
        }
    }

    impl<T: Compo, S: ComponentStorage<T>> Col<T> for Legion<S> {
        fn add_archetype(&mut self, archetype: u32) {
            self.0.insert_archetype(ArchetypeIndex(archetype), None);
        }
        fn push(&mut self, archetype: u32, value: T) {
            let value = std::mem::ManuallyDrop::new(value);
            // SAFETY: the storage takes ownership of the bytes, `value` is never used nor dropped again
            unsafe { self.0.extend_memcopy(ArchetypeIndex(archetype), &*value, 1) };
        }
        #[inline]
        fn get(&self, archetype: u32, index: u32) -> Option<&T> {
            self.0.get(ArchetypeIndex(archetype))?.into_get(index as usize)
        }
    }

    /// `legion`'s default storage, all the components of an archetype in a contiguous buffer
    pub struct PackedPolicy;
    impl Policy for PackedPolicy {
        type Col<T: Compo> = Legion<PackedStorage<T>>;
        const NAME: &'static str = "packed";
    }

    /// Plain contiguous storage (a `Vec` like allocation per archetype)
    pub struct PlainPolicy;
    impl Policy for PlainPolicy {
        type Col<T: Compo> = Legion<PlainStorage<T>>;
        const NAME: &'static str = "plain";
    }

    /// Interleaved storage, here every type is alone in its group, i.e., a contiguous storage.
    pub struct InterleavedPolicy;
    impl Policy for InterleavedPolicy {
        type Col<T: Compo> = Legion<InterleavedStorage<T>>;
        const NAME: &'static str = "interleaved";
    }
}

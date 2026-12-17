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
    /// Nodes with different heights go to different archetypes (each `(layout, height)` has its own id).
    /// The height of a node is the value of its `compo::Height` component, `0` if it has none (leaves).
    const SPLIT_BY_HEIGHT: bool = false;
    /// One dedup table per height, see `NodeStore::prepare_insertion_by_height`
    const DEDUP_BY_HEIGHT: bool = false;
    /// Heights above this one share the bucket of this height, for archetypes and dedup tables.
    ///
    /// The nodes of a bucket below the cap all have the same height, so they do not depend on each other.
    /// Those of the last bucket can, but the children of a node are always inserted before it,
    /// so going through the bucket by index still is a valid bottom-up order.
    const HEIGHT_CAP: u32 = u32::MAX;

    /// The bucket of a height, see [`Policy::HEIGHT_CAP`]
    #[inline]
    fn bucket(height: u32) -> usize {
        height.min(Self::HEIGHT_CAP) as usize
    }
}

/// Same columns as `P`, but splits by height the archetypes (`ARCH`) and/or the dedup tables (`DEDUP`).
pub struct HeightSplit<P, const ARCH: bool, const DEDUP: bool, const CAP: u32 = { u32::MAX }>(
    std::marker::PhantomData<P>,
);

impl<P: Policy, const ARCH: bool, const DEDUP: bool, const CAP: u32> Policy
    for HeightSplit<P, ARCH, DEDUP, CAP>
{
    type Col<T: Compo> = P::Col<T>;
    const NAME: &'static str = "height_split";
    const SPLIT_BY_HEIGHT: bool = ARCH;
    const DEDUP_BY_HEIGHT: bool = DEDUP;
    const HEIGHT_CAP: u32 = CAP;
}

/// Archetypes split by height, heights over `CAP` are merged
pub type ByHeight<P, const CAP: u32 = { u32::MAX }> = HeightSplit<P, true, false, CAP>;
/// Dedup tables split by height
pub type DedupByHeight<P> = HeightSplit<P, false, true>;
/// Both
pub type BothByHeight<P, const CAP: u32 = { u32::MAX }> = HeightSplit<P, true, true, CAP>;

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
    use legion::internals::storage::ComponentStorage;
    use legion::internals::storage::archetype::ArchetypeIndex;
    use legion::internals::storage::component_packed::PackedStorage;
    use legion::internals::storage::interleaved::InterleavedStorage;
    use legion::internals::storage::packed::PlainStorage;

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
            self.0
                .get(ArchetypeIndex(archetype))?
                .into_get(index as usize)
        }
    }

    use legion::internals::storage::raw_alloc::RawAlloc;

    /// One `RawAlloc` and a length per archetype, no versions nor epochs.
    pub struct RawCol<T> {
        archetypes: Vec<(RawAlloc<T>, usize)>,
    }

    impl<T> Default for RawCol<T> {
        fn default() -> Self {
            Self { archetypes: vec![] }
        }
    }

    // SAFETY: the column owns its elements like a `Vec<T>` does
    unsafe impl<T: Send> Send for RawCol<T> {}
    unsafe impl<T: Sync> Sync for RawCol<T> {}

    impl<T> Drop for RawCol<T> {
        fn drop(&mut self) {
            for (raw, len) in &mut self.archetypes {
                // SAFETY: the first `len` elements are initialised, and owned by the column
                unsafe {
                    std::ptr::drop_in_place(std::ptr::slice_from_raw_parts_mut(
                        raw.ptr().as_ptr(),
                        *len,
                    ))
                };
            }
        }
    }

    impl<T: Compo> Col<T> for RawCol<T> {
        fn add_archetype(&mut self, archetype: u32) {
            while self.archetypes.len() <= archetype as usize {
                self.archetypes.push((RawAlloc::new(0), 0));
            }
        }
        #[inline]
        fn push(&mut self, archetype: u32, value: T) {
            let (raw, len) = &mut self.archetypes[archetype as usize];
            if *len == raw.capacity() {
                raw.grow((raw.capacity() * 2).max(4));
            }
            // SAFETY: there is room for one more element
            unsafe { raw.ptr().as_ptr().add(*len).write(value) };
            *len += 1;
        }
        #[inline]
        fn get(&self, archetype: u32, index: u32) -> Option<&T> {
            let (raw, len) = self.archetypes.get(archetype as usize)?;
            // SAFETY: the first `len` elements are initialised
            ((index as usize) < *len).then(|| unsafe { &*raw.ptr().as_ptr().add(index as usize) })
        }
    }

    /// Our own columns on top of `legion`'s `RawAlloc`
    pub struct RawPolicy;
    impl Policy for RawPolicy {
        type Col<T: Compo> = RawCol<T>;
        const NAME: &'static str = "raw";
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

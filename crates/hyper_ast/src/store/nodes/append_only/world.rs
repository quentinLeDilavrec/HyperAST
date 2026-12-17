use std::any::{Any, TypeId};
use std::collections::HashMap;

use super::storage::{Col, Policy};
use crate::store::nodes::Compo;

/// The location of an entity, never changes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct AppendId {
    pub archetype: u32,
    pub index: u32,
}

impl std::fmt::Display for AppendId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}:{}", self.archetype, self.index)
    }
}

type Store = Box<dyn Any + Send + Sync>;

/// A component of an entity being inserted. Its value is in the arena of the builder at `offset`,
/// unaligned, and the fn pointers are the type erased operations of its column.
#[derive(Clone, Copy)]
pub(super) struct Item {
    pub(super) ty: TypeId,
    pub(super) offset: usize,
    pub(super) new_store: fn() -> Store,
    pub(super) add_archetype: fn(&mut dyn Any, u32),
    /// moves the value out of the pointer, into the column
    pub(super) push: unsafe fn(&mut dyn Any, u32, *const u8),
    /// drops the value at the pointer
    pub(super) drop_value: unsafe fn(*const u8),
}

impl Item {
    pub(super) fn new<P: Policy, T: Compo>(offset: usize) -> Self {
        Item {
            ty: TypeId::of::<T>(),
            offset,
            new_store: || Box::new(P::Col::<T>::default()),
            add_archetype: |s, a| s.downcast_mut::<P::Col<T>>().unwrap().add_archetype(a),
            push: |s, a, p| {
                // SAFETY: the caller guarantees `p` points to an initialised `T`, that it moves
                let v = unsafe { std::ptr::read_unaligned(p.cast::<T>()) };
                s.downcast_mut::<P::Col<T>>().unwrap().push(a, v)
            },
            drop_value: |p| drop(unsafe { std::ptr::read_unaligned(p.cast::<T>()) }),
        }
    }
}

struct Archetype {
    /// component type, and index of its store
    slots: Box<[(TypeId, u32)]>,
    len: u32,
    /// see [`Policy::bucket`]
    bucket: u32,
}

pub(super) struct World<P> {
    /// one per component type, for all the archetypes
    stores: Vec<(TypeId, Store)>,
    archetypes: Vec<Archetype>,
    /// per height bucket (always `0` if the policy does not split by height)
    layouts: Vec<HashMap<Box<[TypeId]>, u32>>,
    /// reused to look up layouts without allocating
    scratch: Vec<TypeId>,
    len: usize,
    _p: std::marker::PhantomData<P>,
}

impl<P> Default for World<P> {
    fn default() -> Self {
        Self {
            stores: vec![],
            archetypes: vec![],
            layouts: Default::default(),
            scratch: vec![],
            len: 0,
            _p: Default::default(),
        }
    }
}

impl<P: Policy> World<P> {
    pub(super) fn len(&self) -> usize {
        self.len
    }

    pub(super) fn archetype_count(&self) -> usize {
        self.archetypes.len()
    }

    pub(super) fn bucket_of(&self, archetype: u32) -> Option<u32> {
        self.archetypes.get(archetype as usize).map(|a| a.bucket)
    }

    /// `(archetype, length)` of the archetypes of the bucket
    pub(super) fn archetypes_of_bucket(&self, bucket: usize) -> Vec<(u32, u32)> {
        let Some(l) = self.layouts.get(bucket) else {
            return vec![];
        };
        let mut r: Vec<_> = l
            .values()
            .map(|a| (*a, self.archetypes[*a as usize].len))
            .collect();
        r.sort_unstable();
        r
    }

    /// Appends an entity, a component added twice is replaced by the last one.
    ///
    /// Moves the values out of the arena, `items` is left empty.
    ///
    /// # Safety
    /// Each item must have been written at its offset in `arena`, and not moved out already.
    pub(super) unsafe fn spawn(&mut self, items: &mut Vec<Item>, arena: &[u8]) -> AppendId {
        let at = |i: &Item| unsafe { arena.as_ptr().add(i.offset) };
        items.sort_by_key(|i| i.ty); // stable
        // keep the last of each run, in place
        let mut w = 0;
        for r in 0..items.len() {
            if w > 0 && items[w - 1].ty == items[r].ty {
                unsafe { (items[w - 1].drop_value)(at(&items[w - 1])) };
                items[w - 1] = items[r];
            } else {
                items[w] = items[r];
                w += 1;
            }
        }
        items.truncate(w);

        let mut types = std::mem::take(&mut self.scratch);
        types.clear();
        types.extend(items.iter().map(|i| i.ty));
        let bucket = if P::SPLIT_BY_HEIGHT {
            let h = TypeId::of::<crate::store::nodes::compo::Height>();
            // SAFETY: the item was written by `add` with this type
            items.iter().find(|i| i.ty == h).map_or(0, |i| unsafe {
                std::ptr::read_unaligned(at(i).cast::<crate::store::nodes::compo::Height>()).0
            })
        } else {
            0
        };
        let bucket = P::bucket(bucket);
        if self.layouts.len() <= bucket {
            self.layouts.resize_with(bucket + 1, Default::default);
        }
        let a = match self.layouts[bucket].get(&types[..]) {
            Some(a) => *a,
            None => self.new_archetype(bucket, types.clone().into(), items),
        };
        self.scratch = types;

        let arch = &mut self.archetypes[a as usize];
        for (item, (_, s)) in items.iter().zip(arch.slots.iter()) {
            unsafe { (item.push)(&mut *self.stores[*s as usize].1, a, at(item)) };
        }
        items.clear();
        let index = arch.len;
        arch.len += 1;
        self.len += 1;
        AppendId {
            archetype: a,
            index,
        }
    }

    fn new_archetype(&mut self, bucket: usize, types: Box<[TypeId]>, sorted: &[Item]) -> u32 {
        let a = u32::try_from(self.archetypes.len()).expect("too many archetypes");
        let mut slots = vec![];
        for i in sorted {
            let s = match self.stores.iter().position(|(t, _)| *t == i.ty) {
                Some(s) => s,
                None => {
                    self.stores.push((i.ty, (i.new_store)()));
                    self.stores.len() - 1
                }
            };
            (i.add_archetype)(&mut *self.stores[s].1, a);
            slots.push((i.ty, s as u32));
        }
        self.archetypes.push(Archetype {
            slots: slots.into(),
            len: 0,
            bucket: bucket as u32,
        });
        self.layouts[bucket].insert(types, a);
        a
    }

    #[inline]
    pub(super) fn entry(&self, id: AppendId) -> Option<EntryRef<'_, P>> {
        let arch = self.archetypes.get(id.archetype as usize)?;
        (id.index < arch.len).then_some(EntryRef {
            world: self,
            archetype: arch,
            id,
        })
    }
}

pub struct EntryRef<'a, P> {
    world: &'a World<P>,
    archetype: &'a Archetype,
    id: AppendId,
}

impl<P> Clone for EntryRef<'_, P> {
    fn clone(&self) -> Self {
        *self
    }
}
impl<P> Copy for EntryRef<'_, P> {}

impl<'a, P: Policy> EntryRef<'a, P> {
    pub fn id(&self) -> AppendId {
        self.id
    }

    #[inline]
    fn slot<T: 'static>(&self) -> Option<u32> {
        let t = TypeId::of::<T>();
        // archetypes only have a few component types, scanning is faster than a map
        self.archetype
            .slots
            .iter()
            .find_map(|(x, s)| (*x == t).then_some(*s))
    }

    #[inline]
    pub fn get<T: Compo>(&self) -> Option<&'a T> {
        let s = self.slot::<T>()?;
        let col = self.world.stores[s as usize]
            .1
            .downcast_ref::<P::Col<T>>()?;
        col.get(self.id.archetype, self.id.index)
    }

    #[inline]
    pub fn has<T: Compo>(&self) -> bool {
        self.slot::<T>().is_some()
    }
}

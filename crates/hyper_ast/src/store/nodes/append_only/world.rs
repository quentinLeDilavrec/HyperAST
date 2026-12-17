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

/// An item of an entity being inserted, with the type erased operations of its column.
pub(super) struct Item {
    pub(super) ty: TypeId,
    pub(super) value: Box<dyn Any + Send + Sync>,
    pub(super) new_store: fn() -> Store,
    pub(super) add_archetype: fn(&mut dyn Any, u32),
    pub(super) push: fn(&mut dyn Any, u32, Box<dyn Any + Send + Sync>),
}

impl Item {
    pub(super) fn new<P: Policy, T: Compo>(value: T) -> Self {
        Item {
            ty: TypeId::of::<T>(),
            value: Box::new(value),
            new_store: || Box::new(P::Col::<T>::default()),
            add_archetype: |s, a| s.downcast_mut::<P::Col<T>>().unwrap().add_archetype(a),
            push: |s, a, v| {
                let v = *v.downcast::<T>().unwrap_or_else(|_| unreachable!());
                s.downcast_mut::<P::Col<T>>().unwrap().push(a, v)
            },
        }
    }
}

struct Archetype {
    /// component type, and index of its store
    slots: Box<[(TypeId, u32)]>,
    len: u32,
}

pub(super) struct World<P> {
    /// one per component type, for all the archetypes
    stores: Vec<(TypeId, Store)>,
    archetypes: Vec<Archetype>,
    layouts: HashMap<Box<[TypeId]>, u32>,
    len: usize,
    _p: std::marker::PhantomData<P>,
}

impl<P> Default for World<P> {
    fn default() -> Self {
        Self {
            stores: vec![],
            archetypes: vec![],
            layouts: Default::default(),
            len: 0,
            _p: Default::default(),
        }
    }
}

impl<P: Policy> World<P> {
    pub(super) fn len(&self) -> usize {
        self.len
    }

    /// Appends an entity, a component added twice is replaced by the last one.
    pub(super) fn spawn(&mut self, mut items: Vec<Item>) -> AppendId {
        items.sort_by_key(|i| i.ty); // stable
        let mut sorted: Vec<Item> = Vec::with_capacity(items.len());
        for i in items {
            match sorted.last_mut() {
                Some(last) if last.ty == i.ty => *last = i,
                _ => sorted.push(i),
            }
        }
        let types: Box<[TypeId]> = sorted.iter().map(|i| i.ty).collect();
        let a = match self.layouts.get(&types) {
            Some(a) => *a,
            None => self.new_archetype(types, &sorted),
        };
        let arch = &mut self.archetypes[a as usize];
        for (item, (_, s)) in sorted.into_iter().zip(arch.slots.iter()) {
            (item.push)(&mut *self.stores[*s as usize].1, a, item.value);
        }
        let index = arch.len;
        arch.len += 1;
        self.len += 1;
        AppendId {
            archetype: a,
            index,
        }
    }

    fn new_archetype(&mut self, types: Box<[TypeId]>, sorted: &[Item]) -> u32 {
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
        });
        self.layouts.insert(types, a);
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
        let col = self.world.stores[s as usize].1.downcast_ref::<P::Col<T>>()?;
        col.get(self.id.archetype, self.id.index)
    }

    #[inline]
    pub fn has<T: Compo>(&self) -> bool {
        self.slot::<T>().is_some()
    }
}

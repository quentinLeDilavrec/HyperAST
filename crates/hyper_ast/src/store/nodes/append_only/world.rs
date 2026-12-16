use std::any::{Any, TypeId};
use std::collections::HashMap;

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

/// A column of components of the same type.
pub(super) trait Column: Any + Send + Sync {
    fn as_any(&self) -> &dyn Any;
    fn push_any(&mut self, value: Box<dyn Any + Send + Sync>);
}

impl<T: 'static + Send + Sync> Column for Vec<T> {
    fn as_any(&self) -> &dyn Any {
        self
    }

    fn push_any(&mut self, value: Box<dyn Any + Send + Sync>) {
        match value.downcast::<T>() {
            Ok(v) => self.push(*v),
            Err(_) => unreachable!("a column only receives its own type"),
        }
    }
}

pub(super) type NewColumn = fn() -> Box<dyn Column>;

pub(super) fn new_column<T: 'static + Send + Sync>() -> Box<dyn Column> {
    Box::new(Vec::<T>::new())
}

/// The entities with the same set of component types.
pub(super) struct Archetype {
    /// sorted
    types: Box<[TypeId]>,
    columns: Box<[Box<dyn Column>]>,
    len: u32,
}

impl Archetype {
    #[inline]
    pub(super) fn column<T: 'static>(&self) -> Option<&Vec<T>> {
        let t = TypeId::of::<T>();
        // archetypes only have a few component types, scanning is faster than a map
        let i = self.types.iter().position(|x| *x == t)?;
        self.columns[i].as_any().downcast_ref()
    }

    #[inline]
    pub(super) fn has<T: 'static>(&self) -> bool {
        self.types.contains(&TypeId::of::<T>())
    }
}

/// An item of an entity being inserted.
pub(super) struct Item {
    pub(super) ty: TypeId,
    pub(super) value: Box<dyn Any + Send + Sync>,
    pub(super) new_column: NewColumn,
}

#[derive(Default)]
pub(super) struct World {
    archetypes: Vec<Archetype>,
    layouts: HashMap<Box<[TypeId]>, u32>,
    len: usize,
}

impl World {
    pub(super) fn len(&self) -> usize {
        self.len
    }

    /// Appends an entity, a component added twice is replaced by the last one.
    pub(super) fn spawn(&mut self, mut items: Vec<Item>) -> AppendId {
        // stable, such that the last of the duplicates is the last of the run
        items.sort_by_key(|i| i.ty);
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
            None => {
                let a = u32::try_from(self.archetypes.len()).expect("too many archetypes");
                let columns = sorted.iter().map(|i| (i.new_column)()).collect();
                self.archetypes.push(Archetype {
                    types: types.clone(),
                    columns,
                    len: 0,
                });
                self.layouts.insert(types, a);
                a
            }
        };
        let arch = &mut self.archetypes[a as usize];
        for (c, i) in arch.columns.iter_mut().zip(sorted) {
            c.push_any(i.value);
        }
        let index = arch.len;
        arch.len += 1;
        self.len += 1;
        AppendId { archetype: a, index }
    }

    #[inline]
    pub(super) fn entry(&self, id: AppendId) -> Option<EntryRef<'_>> {
        let arch = self.archetypes.get(id.archetype as usize)?;
        (id.index < arch.len).then_some(EntryRef {
            archetype: arch,
            id,
        })
    }
}

#[derive(Clone, Copy)]
pub struct EntryRef<'a> {
    archetype: &'a Archetype,
    id: AppendId,
}

impl<'a> EntryRef<'a> {
    pub fn id(&self) -> AppendId {
        self.id
    }

    #[inline]
    pub fn get<T: 'static + Send + Sync>(&self) -> Option<&'a T> {
        self.archetype
            .column::<T>()
            .map(|c| &c[self.id.index as usize])
    }

    #[inline]
    pub fn has<T: 'static + Send + Sync>(&self) -> bool {
        self.archetype.has::<T>()
    }
}

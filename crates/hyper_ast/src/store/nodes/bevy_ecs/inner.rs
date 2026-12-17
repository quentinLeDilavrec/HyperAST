use std::ops::Deref;

use crate::compat::DefaultHashBuilder;
use bevy_ecs::component::Component;
use num::ToPrimitive as _;

use crate::store::defaults::LabelIdentifier;
use crate::store::nodes::{self, compo};
use crate::utils::make_hash;

#[derive(Default)]
pub struct NodeStore {
    dedup: hashbrown::HashMap<NodeIdentifier, (), ()>,
    #[doc(hidden)]
    pub inner: NodeStoreInner,
}

#[derive(Default)]
pub struct NodeStoreInner<W = bevy_ecs::world::World> {
    #[cfg(feature = "subtree-stats")]
    stats: crate::store::nodes::NodeStoreStats,
    internal: W,
    hasher: DefaultHashBuilder, // TODO try https://github.com/ogxd/gxhash
}

impl crate::types::NStore for NodeStoreInner {
    type IdN = NodeIdentifier;
    type Idx = u16;
}

impl<'a> crate::types::lending::NLending<'a, NodeIdentifier> for NodeStoreInner {
    type N = HashedNodeRef<'a, NodeIdentifier>;
}

impl crate::types::lending::NodeStore<NodeIdentifier> for NodeStoreInner {
    fn resolve(
        &self,
        id: &NodeIdentifier,
    ) -> <Self as crate::types::lending::NLending<'_, NodeIdentifier>>::N {
        self.internal
            .get_entity(*id)
            .map(|x| HashedNodeRef::new(x))
            .unwrap()
    }
}

impl crate::types::NStore for &NodeStoreInner {
    type IdN = NodeIdentifier;
    type Idx = u16;
}

impl<'a> crate::types::lending::NLending<'a, NodeIdentifier> for &NodeStoreInner {
    type N = HashedNodeRef<'a, NodeIdentifier>;
}

impl crate::types::lending::NodeStore<NodeIdentifier> for &NodeStoreInner {
    fn resolve(
        &self,
        id: &NodeIdentifier,
    ) -> <Self as crate::types::lending::NLending<'_, NodeIdentifier>>::N {
        self.internal
            .get_entity(*id)
            .map(|x| HashedNodeRef::new(x))
            .unwrap()
    }
}

impl NodeStoreInner {
    pub fn len(&self) -> usize {
        self.internal.entities().len() as usize
    }
    #[cfg(feature = "subtree-stats")]
    pub fn stats(&mut self) -> &mut nodes::NodeStoreStats {
        &mut self.stats
    }
}

// ------ NodeStore Impls

impl crate::types::NStore for NodeStore {
    type IdN = NodeIdentifier;
    type Idx = u16;
}

impl<'a> crate::types::lending::NLending<'a, NodeIdentifier> for NodeStore {
    type N = HashedNodeRef<'a, NodeIdentifier>;
}

impl crate::types::lending::NodeStore<NodeIdentifier> for NodeStore {
    fn resolve(
        &self,
        id: &NodeIdentifier,
    ) -> <Self as crate::types::lending::NLending<'_, NodeIdentifier>>::N {
        self.inner.resolve(id)
    }
}

impl crate::types::NStoreRefAssoc for NodeStore {
    type S = NodeStoreInner;
}

// ------ Construction supports

impl NodeStore {
    pub fn prepare_insertion<'a, Eq: Fn(EntryRef) -> bool, V: std::hash::Hash>(
        &'a mut self,
        hashable: &V,
        eq: Eq,
    ) -> PendingInsert<'a> {
        let Self {
            dedup,
            inner: NodeStoreInner {
                internal: backend, ..
            },
        } = self;
        let hash = make_hash(&self.inner.hasher, hashable);
        let entry = dedup.raw_entry_mut().from_hash(hash, |symbol| {
            let r = eq(backend.get_entity(*symbol).unwrap());
            r
        });
        PendingInsert(entry, (hash, &mut self.inner))
    }

    pub fn insert_after_prepare<T>(
        PreparedVacant(vacant, (hash, inner)): PreparedVacant<'_>,
        components: T,
    ) -> bevy_ecs::entity::Entity
    where
        T: bevy_ecs::bundle::Bundle,
    {
        let (&mut symbol, _) = {
            let symbol = inner.internal.spawn(components).id();
            vacant.insert_with_hasher(hash, symbol, (), |id| {
                let node: HashedNodeRef<'_, NodeIdentifier> = inner
                    .internal
                    .get_entity(*id)
                    .map(|x| HashedNodeRef::new(x))
                    .unwrap();

                make_hash(&inner.hasher, &node)
            })
        };
        symbol
    }

    /// uses the dyn builder see [`super::dyn_builder::EntityBuilder`]
    pub fn insert_built_after_prepare(
        PreparedVacant(vacant, (hash, inner)): PreparedVacant<'_>,
        components: super::dyn_builder::BuiltEntity,
    ) -> bevy_ecs::entity::Entity {
        let mut e = inner.internal.spawn_empty();
        components.apply(&mut e);
        let symbol = e.id();
        let hasher = |id: &bevy_ecs::entity::Entity| {
            let node: HashedNodeRef<'_, NodeIdentifier> = inner
                .internal
                .get_entity(*id)
                .map(|x| HashedNodeRef::new(x))
                .unwrap();
            make_hash(&inner.hasher, &node)
        };
        *vacant.insert_with_hasher(hash, symbol, (), hasher).0
    }
}

/// A dedup slot that is known to be vacant, see [`PendingInsert::vacant`]
pub struct PreparedVacant<'a>(
    pub crate::compat::hash_map::RawVacantEntryMut<'a, bevy_ecs::entity::Entity, (), ()>,
    pub (u64, &'a mut NodeStoreInner),
);

impl<'a> PreparedVacant<'a> {
    pub fn insert_built(
        self,
        components: super::dyn_builder::BuiltEntity,
    ) -> bevy_ecs::entity::Entity {
        NodeStore::insert_built_after_prepare(self, components)
    }
}

pub struct PendingInsert<'a>(
    crate::compat::hash_map::RawEntryMut<'a, bevy_ecs::entity::Entity, (), ()>,
    (u64, &'a mut NodeStoreInner),
);

impl<'a> PendingInsert<'a> {
    pub fn occupied_id(&self) -> Option<NodeIdentifier> {
        match &self.0 {
            hashbrown::hash_map::RawEntryMut::Occupied(occupied) => Some(*occupied.key()),
            _ => None,
        }
    }

    pub fn resolve<T>(&self, id: NodeIdentifier) -> HashedNodeRef<'_, T> {
        (self.1.1.internal.get_entity(id))
            .map(|x| HashedNodeRef::new(x))
            .unwrap()
    }

    pub fn occupied(&'a self) -> Option<(NodeIdentifier, (u64, &'a NodeStoreInner))> {
        match &self.0 {
            hashbrown::hash_map::RawEntryMut::Occupied(occupied) => {
                Some((*occupied.key(), (self.1.0, self.1.1)))
            }
            _ => None,
        }
    }

    pub fn vacant(self) -> PreparedVacant<'a> {
        match self.0 {
            hashbrown::hash_map::RawEntryMut::Vacant(vacant) => PreparedVacant(vacant, self.1),
            _ => panic!("only call this if occupied_id() returns None"),
        }
    }
}

#[inline]
pub fn eq_node<'a, K, L, I>(
    kind: &'a K,
    label_id: Option<&'a L>,
    children: &'a [I],
) -> impl Fn(EntryRef) -> bool + 'a
where
    K: Eq + Copy + Component,
    L: Eq + Copy + Component,
    I: Eq,
    compo::CS<I>: Component,
    compo::CS0<I, 1>: Component,
    compo::CS0<I, 2>: Component,
{
    move |x: EntryRef| {
        if x.get::<K>() != Some(kind) {
            return false;
        }
        if x.get::<L>() != label_id {
            return false;
        }
        eq_node_cs(children)(x)
    }
}

/// Compares the children, which are stored as `CS0<_, 1>`, `CS0<_, 2>` or `CS` depending on their number,
/// see `BasicAccumulator::add_primary`, same as `legion`'s `eq_node_cs`.
#[inline]
pub fn eq_node_cs<I>(children: &[I]) -> impl Fn(EntryRef) -> bool + '_
where
    I: Eq,
    compo::CS<I>: Component,
    compo::CS0<I, 1>: Component,
    compo::CS0<I, 2>: Component,
{
    move |x: EntryRef| match children.len() {
        0 => true,
        1 => x
            .get::<compo::CS0<I, 1>>()
            .is_some_and(|cs| cs.0[..] == *children),
        2 => x
            .get::<compo::CS0<I, 2>>()
            .is_some_and(|cs| cs.0[..] == *children),
        _ => x.get::<compo::CS<I>>().is_some_and(|cs| *cs.0 == *children),
    }
}

#[inline]
pub fn eq_space<'a, K, L>(kind: &'a K, label_id: &'a L) -> impl Fn(EntryRef) -> bool + 'a
where
    K: Eq + Copy + Component,
    L: Eq + Copy + Component,
{
    move |x: EntryRef| {
        let t = x.get::<K>();
        if t != Some(kind) {
            return false;
        }
        let l = x.get::<L>();
        if l != Some(label_id) {
            return false;
        }
        true
    }
}

// ------------dyn_builder---------

impl nodes::GatherAttrErazed for bevy_ecs::world::EntityWorldMut<'_> {
    fn add<T: nodes::Compo>(&mut self, component: T) -> &mut Self {
        self.insert(component)
    }
}

impl nodes::GatherAttrErazed for &mut bevy_ecs::world::EntityWorldMut<'_> {
    fn add<T: nodes::Compo>(&mut self, component: T) -> &mut Self {
        self.insert(component);
        self
    }
}

// ------------elem.rs------------

pub type NodeIdentifier = bevy_ecs::entity::Entity;

pub type EntryRef<'a> = bevy_ecs::world::EntityRef<'a>;

#[derive(ref_cast::RefCast)]
#[repr(transparent)]
pub struct HashedNodeRef<'a, T = NodeIdentifier>(
    pub(super) EntryRef<'a>,
    std::marker::PhantomData<T>,
);

impl crate::types::NodeId for NodeIdentifier {
    type IdN = Self;
    fn as_id(&self) -> &Self::IdN {
        self
    }
    unsafe fn from_id(id: Self::IdN) -> Self {
        id
    }

    unsafe fn from_ref_id(id: &Self::IdN) -> &Self {
        id
    }
}

impl<'a, T> HashedNodeRef<'a, T> {
    pub fn new(entry: EntryRef<'a>) -> Self {
        HashedNodeRef(entry, std::marker::PhantomData)
    }
}

impl<Id> PartialEq for HashedNodeRef<'_, Id> {
    fn eq(&self, other: &Self) -> bool {
        self.0.id() == other.0.id()
    }
}

impl<Id> Eq for HashedNodeRef<'_, Id> {}

impl<Id> std::hash::Hash for HashedNodeRef<'_, Id> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        use crate::hashed::SyntaxNodeHashsKinds;
        crate::types::WithHashs::hash(self, SyntaxNodeHashsKinds::default()).hash(state)
    }
}

impl<Id> std::fmt::Debug for HashedNodeRef<'_, Id> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("bevy::HashedNodeRef")
            .field(&self.0.location())
            .finish()
    }
}

impl<'a, T> Deref for HashedNodeRef<'a, T> {
    type Target = EntryRef<'a>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl<'a, T> crate::types::Node for HashedNodeRef<'a, T> {}

impl<'a, T: crate::types::NodeId> crate::types::Stored for HashedNodeRef<'a, T> {
    type TreeId = T;
}

impl<'a, T: crate::types::NodeId> crate::types::CLending<'a, u16, T::IdN> for HashedNodeRef<'_, T> {
    type Children = crate::types::ChildrenSlice<'a, T::IdN>;
}

impl<'a, T: crate::types::NodeId<IdN = NodeIdentifier>> HashedNodeRef<'a, T> {
    pub fn cs(&self) -> Option<crate::types::LendC<'_, Self, u16, NodeIdentifier>> {
        self.0
            .get::<compo::CS<NodeIdentifier>>()
            .map(|x| (*x.0).into())
            .or_else(|| {
                self.0
                    .get::<compo::CS0<NodeIdentifier, 1>>()
                    .map(|x| (&x.0).into())
            })
            .or_else(|| {
                self.0
                    .get::<compo::CS0<NodeIdentifier, 2>>()
                    .map(|x| (&x.0).into())
            })
    }
}

impl<'a, T: crate::types::NodeId<IdN = NodeIdentifier>> crate::types::WithChildren
    for HashedNodeRef<'a, T>
{
    type ChildIdx = u16;

    fn child_count(&self) -> u16 {
        self.cs()
            .map_or(0, |x| {
                use crate::types::Children;
                let c: u16 = x.child_count();
                c
            })
            .to_u16()
            .expect("too much children")
    }

    fn child(&self, idx: &Self::ChildIdx) -> Option<NodeIdentifier> {
        self.cs()?.0.get(idx.to_usize().unwrap()).map(|x| *x)
    }

    fn child_rev(&self, idx: &Self::ChildIdx) -> Option<NodeIdentifier> {
        let v = self.cs()?;
        use crate::types::Children;
        let c: Self::ChildIdx = v.child_count();
        let c = c.checked_sub(idx.checked_add(1)?)?;
        v.get(c).cloned()
    }

    fn children(
        &self,
    ) -> Option<
        crate::types::LendC<'_, Self, Self::ChildIdx, <Self::TreeId as crate::types::NodeId>::IdN>,
    > {
        self.cs()
    }
}

impl<'a, Id> crate::store::nodes::ErasedHolder for HashedNodeRef<'a, Id> {
    unsafe fn unerase_ref_unchecked<T: 'static + crate::store::nodes::Compo>(
        &self,
        tid: std::any::TypeId,
    ) -> Option<&T> {
        if tid == std::any::TypeId::of::<T>() {
            self.get()
        } else {
            None
        }
    }
    fn unerase_ref<T: 'static + Send + Sync>(&self, _tid: std::any::TypeId) -> Option<&T> {
        unreachable!()
    }
}

impl<'a, T> crate::types::Labeled for HashedNodeRef<'a, T> {
    type Label = LabelIdentifier;

    fn get_label_unchecked(&self) -> &LabelIdentifier {
        self.0
            .get::<LabelIdentifier>()
            .expect("check with self.has_label()")
    }

    fn try_get_label(&self) -> Option<&Self::Label> {
        self.0.get::<LabelIdentifier>()
    }
}

impl<'a, Id: crate::types::NodeId<IdN = NodeIdentifier>> crate::types::Tree
    for HashedNodeRef<'a, Id>
{
    fn has_children(&self) -> bool {
        self.cs()
            .map(|x| !crate::types::Childrn::is_empty(&x))
            .unwrap_or(false)
    }

    fn has_label(&self) -> bool {
        self.0.get::<LabelIdentifier>().is_some()
    }
}

// ------------more.rs------------

impl<'a, T> crate::types::WithHashs for HashedNodeRef<'a, T> {
    type HK = crate::hashed::SyntaxNodeHashsKinds;
    type HP = crate::nodes::HashSize;

    fn hash(&self, kind: impl std::ops::Deref<Target = Self::HK>) -> Self::HP {
        use crate::hashed::SyntaxNodeHashs;
        let compo = self.0.get_ref::<SyntaxNodeHashs<Self::HP>>().unwrap();
        crate::hashed::NodeHashs::hash(&*compo, &kind)
    }
}

/// Language marker component.
///
/// Unlike legion, bevy archetypes do not preserve the insertion order of components,
/// thus the language cannot be recovered from the first component of the layout.
/// Every node should hold exactly one of these.
#[derive(Component)]
pub struct LangMark(nodes::LangId);

impl LangMark {
    pub fn of<L: 'static>() -> Self {
        Self(nodes::LangId::new::<L>())
    }
}

impl<Id> crate::store::nodes::PolyglotHolder for HashedNodeRef<'_, Id> {
    fn lang_id(&self) -> crate::store::nodes::LangId {
        let m = self
            .0
            .get::<LangMark>()
            .expect("all nodes in the HyperAST should have a language marker");
        crate::store::nodes::LangId {
            id: m.0.id,
            #[cfg(debug_assertions)]
            name: m.0.name,
        }
    }
}

impl<T> crate::types::WithStats for HashedNodeRef<'_, T> {
    fn size(&self) -> usize {
        self.0
            .get::<compo::Size>()
            .and_then(|x| x.0.to_usize())
            .unwrap_or(1)
    }

    fn height(&self) -> usize {
        self.0
            .get::<compo::Height>()
            .and_then(|x| x.0.to_usize())
            .unwrap_or(1)
    }

    fn line_count(&self) -> usize {
        self.0
            .get::<compo::LineCount>()
            .and_then(|x| x.0.to_usize())
            .unwrap_or(0)
    }
}

impl<T> HashedNodeRef<'_, T> {
    pub fn size_no_spaces(&self) -> usize {
        self.0
            .get::<compo::SizeNoSpaces>()
            .and_then(|x| x.0.to_usize())
            .unwrap_or(1)
    }
}

impl<T> crate::types::WithSerialization for HashedNodeRef<'_, T> {
    fn try_bytes_len(&self) -> Option<usize> {
        self.0
            .get::<compo::BytesLen>()
            .map(|x| x.0.to_usize().unwrap())
    }
}

impl<T> crate::types::WithPrecompQueries for HashedNodeRef<'_, T> {
    fn wont_match_given_precomputed_queries(&self, needed: u16) -> bool {
        if needed == 0 {
            return false;
        }
        let Some(v) = self.0.get::<compo::Precomp<u16>>() else {
            return self.0.get::<compo::PrecompFlag>().is_some();
        };
        v.0 & needed != needed
    }
}

impl<T: crate::types::NodeId<IdN = NodeIdentifier>> crate::types::WithRoles
    for HashedNodeRef<'_, T>
{
    /// Actually `at` works as a structural offset when hidden children can hold fields.
    fn role_at<Role: 'static + Copy + Sync + Send>(&self, at: u16) -> Option<Role> {
        let r = &self.0.get::<compo::Roles<Role>>()?.0;
        let ro = self.0.get::<compo::RoleOffsets>()?;
        for (i, &ro) in ro.0.as_ref().iter().enumerate() {
            if ro as u16 > at {
                return None;
            } else if ro as u16 == at {
                return Some(r[i]);
            }
        }
        None
    }

    fn role_at_and_has_later<Role: 'static + Copy + Sync + Send + PartialEq>(
        &self,
        at: u16,
    ) -> Option<(Role, bool)> {
        let r = &self.0.get::<compo::Roles<Role>>()?.0;
        let ro = self.0.get::<compo::RoleOffsets>()?;
        for (i, &ro) in ro.0.as_ref().iter().enumerate() {
            if ro as u16 > at {
                return None;
            } else if ro as u16 == at {
                let res = r[i];
                return Some((res, r[i + 1..].contains(&res)));
            }
        }
        None
    }
}

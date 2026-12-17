use num::ToPrimitive as _;

use crate::compat::DefaultHashBuilder;
use crate::store::defaults::LabelIdentifier;
use crate::store::nodes::{self, compo};
use crate::utils::make_hash;

use super::AppendId;
use super::storage::{Policy, VecPolicy};
use super::world::{self, World};
use crate::store::nodes::Compo as Component;

pub struct NodeStore<P: Policy = VecPolicy> {
    /// one table per height if [`Policy::DEDUP_BY_HEIGHT`], only the first one otherwise
    dedup: Vec<hashbrown::HashMap<NodeIdentifier, (), ()>>,
    #[doc(hidden)]
    pub inner: NodeStoreInner<P>,
}

pub struct NodeStoreInner<P: Policy = VecPolicy> {
    #[cfg(feature = "subtree-stats")]
    stats: crate::store::nodes::NodeStoreStats,
    internal: World<P>,
    hasher: DefaultHashBuilder,
}

impl<P: Policy> Default for NodeStore<P> {
    fn default() -> Self {
        Self {
            dedup: Default::default(),
            inner: Default::default(),
        }
    }
}

impl<P: Policy> Default for NodeStoreInner<P> {
    fn default() -> Self {
        Self {
            #[cfg(feature = "subtree-stats")]
            stats: Default::default(),
            internal: Default::default(),
            hasher: Default::default(),
        }
    }
}

impl<P: Policy> crate::types::NStore for NodeStoreInner<P> {
    type IdN = NodeIdentifier;
    type Idx = u16;
}

impl<'a, P: Policy> crate::types::lending::NLending<'a, NodeIdentifier> for NodeStoreInner<P> {
    type N = HashedNodeRef<'a, NodeIdentifier, P>;
}

impl<P: Policy> crate::types::lending::NodeStore<NodeIdentifier> for NodeStoreInner<P> {
    fn resolve(
        &self,
        id: &NodeIdentifier,
    ) -> <Self as crate::types::lending::NLending<'_, NodeIdentifier>>::N {
        self.internal
            .entry(*id)
            .map(|x| HashedNodeRef::<NodeIdentifier, P>::new(x))
            .unwrap()
    }
}

impl<P: Policy> crate::types::NStore for &NodeStoreInner<P> {
    type IdN = NodeIdentifier;
    type Idx = u16;
}

impl<'a, P: Policy> crate::types::lending::NLending<'a, NodeIdentifier> for &NodeStoreInner<P> {
    type N = HashedNodeRef<'a, NodeIdentifier, P>;
}

impl<P: Policy> crate::types::lending::NodeStore<NodeIdentifier> for &NodeStoreInner<P> {
    fn resolve(
        &self,
        id: &NodeIdentifier,
    ) -> <Self as crate::types::lending::NLending<'_, NodeIdentifier>>::N {
        (*self).resolve(id)
    }
}

impl<P: Policy> NodeStoreInner<P> {
    pub fn len(&self) -> usize {
        self.internal.len()
    }
    /// The height bucket of the node, see [`Policy::bucket`].
    ///
    /// With [`Policy::SPLIT_BY_HEIGHT`], nodes of a bucket below [`Policy::HEIGHT_CAP`] can all be processed in parallel,
    /// they only depend on nodes of lower buckets.
    pub fn bucket_of(&self, id: NodeIdentifier) -> Option<u32> {
        self.internal.bucket_of(id.archetype)
    }
    /// `(archetype, number of nodes)` of the archetypes of a bucket, their ids are `AppendId { archetype, index: 0..len }`
    pub fn archetypes_of_bucket(&self, bucket: usize) -> Vec<(u32, u32)> {
        self.internal.archetypes_of_bucket(bucket)
    }
    /// number of archetypes, see [`Policy::SPLIT_BY_HEIGHT`]
    pub fn archetype_count(&self) -> usize {
        self.internal.archetype_count()
    }
    #[cfg(feature = "subtree-stats")]
    pub fn stats(&mut self) -> &mut nodes::NodeStoreStats {
        &mut self.stats
    }
}

// ------ NodeStore Impls

impl<P: Policy> crate::types::NStore for NodeStore<P> {
    type IdN = NodeIdentifier;
    type Idx = u16;
}

impl<'a, P: Policy> crate::types::lending::NLending<'a, NodeIdentifier> for NodeStore<P> {
    type N = HashedNodeRef<'a, NodeIdentifier, P>;
}

impl<P: Policy> crate::types::lending::NodeStore<NodeIdentifier> for NodeStore<P> {
    fn resolve(
        &self,
        id: &NodeIdentifier,
    ) -> <Self as crate::types::lending::NLending<'_, NodeIdentifier>>::N {
        self.inner.resolve(id)
    }
}

impl<P: Policy> crate::types::NStoreRefAssoc for NodeStore<P> {
    type S = NodeStoreInner<P>;
}

// ------ Construction supports

impl<P: Policy> NodeStore<P> {
    pub fn prepare_insertion<'a, Eq: Fn(EntryRef<P>) -> bool, V: std::hash::Hash>(
        &'a mut self,
        hashable: &V,
        eq: Eq,
    ) -> PendingInsert<'a, P> {
        self.prepare_insertion_by_height(0, hashable, eq)
    }

    /// Nodes of different heights are never equal, so with [`Policy::DEDUP_BY_HEIGHT`]
    /// each height has its own (smaller) table. The same node must always be given the same height.
    pub fn prepare_insertion_by_height<'a, Eq: Fn(EntryRef<P>) -> bool, V: std::hash::Hash>(
        &'a mut self,
        height: u32,
        hashable: &V,
        eq: Eq,
    ) -> PendingInsert<'a, P> {
        let Self {
            dedup,
            inner: NodeStoreInner {
                internal: backend, ..
            },
        } = self;
        let bucket = if P::DEDUP_BY_HEIGHT {
            P::bucket(height)
        } else {
            0
        };
        if dedup.len() <= bucket {
            dedup.resize_with(bucket + 1, Default::default);
        }
        let dedup = &mut dedup[bucket];
        let hash = make_hash(&self.inner.hasher, hashable);
        let entry = dedup.raw_entry_mut().from_hash(hash, |symbol| {
            let r = eq(backend.entry(*symbol).unwrap());
            r
        });
        PendingInsert(entry, (hash, &mut self.inner))
    }

    /// uses the dyn builder see [`super::dyn_builder::EntityBuilder`]
    pub fn insert_built_after_prepare(
        PreparedVacant(vacant, (hash, inner)): PreparedVacant<'_, P>,
        components: super::dyn_builder::BuiltEntity,
    ) -> NodeIdentifier {
        let symbol = components.spawn(&mut inner.internal);
        Self::finish_insert(vacant, hash, inner, symbol)
    }

    fn finish_insert(
        vacant: crate::compat::hash_map::RawVacantEntryMut<'_, NodeIdentifier, (), ()>,
        hash: u64,
        inner: &NodeStoreInner<P>,
        symbol: NodeIdentifier,
    ) -> NodeIdentifier {
        let hasher = |id: &NodeIdentifier| {
            let node: HashedNodeRef<'_, NodeIdentifier, P> = inner
                .internal
                .entry(*id)
                .map(|x| HashedNodeRef::<NodeIdentifier, P>::new(x))
                .unwrap();
            make_hash(&inner.hasher, &node)
        };
        *vacant.insert_with_hasher(hash, symbol, (), hasher).0
    }
}

/// A dedup slot that is known to be vacant, see [`PendingInsert::vacant`]
pub struct PreparedVacant<'a, P: Policy = VecPolicy>(
    pub crate::compat::hash_map::RawVacantEntryMut<'a, NodeIdentifier, (), ()>,
    pub (u64, &'a mut NodeStoreInner<P>),
);

impl<'a, P: Policy> PreparedVacant<'a, P> {
    pub fn insert_built(self, components: super::dyn_builder::BuiltEntity) -> NodeIdentifier {
        NodeStore::<P>::insert_built_after_prepare(self, components)
    }
}

pub struct PendingInsert<'a, P: Policy = VecPolicy>(
    crate::compat::hash_map::RawEntryMut<'a, NodeIdentifier, (), ()>,
    (u64, &'a mut NodeStoreInner<P>),
);

impl<'a, P: Policy> PendingInsert<'a, P> {
    pub fn occupied_id(&self) -> Option<NodeIdentifier> {
        match &self.0 {
            hashbrown::hash_map::RawEntryMut::Occupied(occupied) => Some(*occupied.key()),
            _ => None,
        }
    }

    pub fn resolve<T>(&self, id: NodeIdentifier) -> HashedNodeRef<'_, T, P> {
        (self.1.1.internal.entry(id))
            .map(|x| HashedNodeRef::<T, P>::new(x))
            .unwrap()
    }

    pub fn occupied(&'a self) -> Option<(NodeIdentifier, (u64, &'a NodeStoreInner<P>))> {
        match &self.0 {
            hashbrown::hash_map::RawEntryMut::Occupied(occupied) => {
                Some((*occupied.key(), (self.1.0, self.1.1)))
            }
            _ => None,
        }
    }

    pub fn vacant(self) -> PreparedVacant<'a, P> {
        match self.0 {
            hashbrown::hash_map::RawEntryMut::Vacant(vacant) => PreparedVacant(vacant, self.1),
            _ => panic!("only call this if occupied_id() returns None"),
        }
    }
}

#[inline]
pub fn eq_node<'a, P: Policy, K, L, I>(
    kind: &'a K,
    label_id: Option<&'a L>,
    children: &'a [I],
) -> impl Fn(EntryRef<P>) -> bool + 'a
where
    K: Eq + Copy + Component,
    L: Eq + Copy + Component,
    I: Eq,
    compo::CS<I>: Component,
    compo::CS0<I, 1>: Component,
    compo::CS0<I, 2>: Component,
{
    move |x: EntryRef<P>| {
        if get::<P, K>(&x) != Some(kind) {
            return false;
        }
        if get::<P, L>(&x) != label_id {
            return false;
        }
        eq_node_cs(children)(x)
    }
}

/// Compares the children, which are stored as `CS0<_, 1>`, `CS0<_, 2>` or `CS` depending on their number,
/// see `BasicAccumulator::add_primary`, same as `legion`'s `eq_node_cs`.
#[inline]
pub fn eq_node_cs<P: Policy, I>(children: &[I]) -> impl Fn(EntryRef<P>) -> bool + '_
where
    I: Eq,
    compo::CS<I>: Component,
    compo::CS0<I, 1>: Component,
    compo::CS0<I, 2>: Component,
{
    move |x: EntryRef<P>| match children.len() {
        0 => true,
        1 => get::<P, compo::CS0<I, 1>>(&x).is_some_and(|cs| cs.0[..] == *children),
        2 => get::<P, compo::CS0<I, 2>>(&x).is_some_and(|cs| cs.0[..] == *children),
        _ => get::<P, compo::CS<I>>(&x).is_some_and(|cs| *cs.0 == *children),
    }
}

#[inline]
pub fn eq_space<'a, P: Policy, K, L>(
    kind: &'a K,
    label_id: &'a L,
) -> impl Fn(EntryRef<P>) -> bool + 'a
where
    K: Eq + Copy + Component,
    L: Eq + Copy + Component,
{
    move |x: EntryRef<P>| get::<P, K>(&x) == Some(kind) && get::<P, L>(&x) == Some(label_id)
}

// ------------elem.rs------------

pub type NodeIdentifier = AppendId;

pub type EntryRef<'a, P = VecPolicy> = world::EntryRef<'a, P>;

fn get<'s, P: Policy, T: Component>(e: &'s EntryRef<'_, P>) -> Option<&'s T> {
    e.get::<T>()
}

#[repr(transparent)]
pub struct HashedNodeRef<'a, T = NodeIdentifier, P: Policy = VecPolicy>(
    pub(super) EntryRef<'a, P>,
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

impl<'a, T, P: Policy> HashedNodeRef<'a, T, P> {
    pub fn new(entry: EntryRef<'a, P>) -> Self {
        HashedNodeRef(entry, std::marker::PhantomData)
    }

    /// Borrows a component of the node, if present.
    pub fn get<C: Component>(&self) -> Option<&C> {
        get::<P, C>(&self.0)
    }
}

impl<Id, P: Policy> PartialEq for HashedNodeRef<'_, Id, P> {
    fn eq(&self, other: &Self) -> bool {
        self.0.id() == other.0.id()
    }
}

impl<Id, P: Policy> Eq for HashedNodeRef<'_, Id, P> {}

impl<Id, P: Policy> std::hash::Hash for HashedNodeRef<'_, Id, P> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        use crate::hashed::SyntaxNodeHashsKinds;
        crate::types::WithHashs::hash(self, SyntaxNodeHashsKinds::default()).hash(state)
    }
}

impl<Id, P: Policy> std::fmt::Debug for HashedNodeRef<'_, Id, P> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("append_only::HashedNodeRef")
            .field(&self.0.id())
            .finish()
    }
}

impl<'a, T, P: Policy> crate::types::Node for HashedNodeRef<'a, T, P> {}

impl<'a, T: crate::types::NodeId, P: Policy> crate::types::Stored for HashedNodeRef<'a, T, P> {
    type TreeId = T;
}

impl<'a, T: crate::types::NodeId, P: Policy> crate::types::CLending<'a, u16, T::IdN>
    for HashedNodeRef<'_, T, P>
{
    type Children = crate::types::ChildrenSlice<'a, T::IdN>;
}

impl<'a, T: crate::types::NodeId<IdN = NodeIdentifier>, P: Policy> HashedNodeRef<'a, T, P> {
    pub fn cs(&self) -> Option<crate::types::LendC<'_, Self, u16, NodeIdentifier>> {
        self.get::<compo::CS<NodeIdentifier>>()
            .map(|x| (*x.0).into())
            .or_else(|| {
                self.get::<compo::CS0<NodeIdentifier, 1>>()
                    .map(|x| (&x.0).into())
            })
            .or_else(|| {
                self.get::<compo::CS0<NodeIdentifier, 2>>()
                    .map(|x| (&x.0).into())
            })
    }
}

impl<'a, T: crate::types::NodeId<IdN = NodeIdentifier>, P: Policy> crate::types::WithChildren
    for HashedNodeRef<'a, T, P>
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

impl<'a, Id, P: Policy> crate::store::nodes::ErasedHolder for HashedNodeRef<'a, Id, P> {
    unsafe fn unerase_ref_unchecked<T: 'static + crate::store::nodes::Compo>(
        &self,
        tid: std::any::TypeId,
    ) -> Option<&T> {
        if tid == std::any::TypeId::of::<T>() {
            self.0.get::<T>()
        } else {
            None
        }
    }
    fn unerase_ref<T: 'static + Send + Sync>(&self, _tid: std::any::TypeId) -> Option<&T> {
        unreachable!()
    }
}

impl<'a, T, P: Policy> crate::types::Labeled for HashedNodeRef<'a, T, P> {
    type Label = LabelIdentifier;

    fn get_label_unchecked(&self) -> &LabelIdentifier {
        self.get::<LabelIdentifier>()
            .expect("check with self.has_label()")
    }

    fn try_get_label(&self) -> Option<&Self::Label> {
        self.get::<LabelIdentifier>()
    }
}

impl<'a, Id: crate::types::NodeId<IdN = NodeIdentifier>, P: Policy> crate::types::Tree
    for HashedNodeRef<'a, Id, P>
{
    fn has_children(&self) -> bool {
        self.cs()
            .map(|x| !crate::types::Childrn::is_empty(&x))
            .unwrap_or(false)
    }

    fn has_label(&self) -> bool {
        self.0.has::<LabelIdentifier>()
    }
}

// ------------more.rs------------

impl<'a, T, P: Policy> crate::types::WithHashs for HashedNodeRef<'a, T, P> {
    type HK = crate::hashed::SyntaxNodeHashsKinds;
    type HP = crate::nodes::HashSize;

    fn hash(&self, kind: impl std::ops::Deref<Target = Self::HK>) -> Self::HP {
        use crate::hashed::SyntaxNodeHashs;
        let compo = self.get::<SyntaxNodeHashs<Self::HP>>().unwrap();
        crate::hashed::NodeHashs::hash(compo, &kind)
    }
}

/// Language marker component.
///
/// Unlike legion, archetypes do not preserve the insertion order of components,
/// thus the language cannot be recovered from the first component of the layout.
/// Every node should hold exactly one of these.
#[cfg_attr(feature = "bevy_ecs", derive(bevy_ecs::component::Component))]
pub struct LangMark(nodes::LangId);

impl LangMark {
    pub fn of<L: 'static>() -> Self {
        Self(nodes::LangId::new::<L>())
    }
}

impl<Id, P: Policy> crate::store::nodes::PolyglotHolder for HashedNodeRef<'_, Id, P> {
    fn lang_id(&self) -> crate::store::nodes::LangId {
        let m = self
            .get::<LangMark>()
            .expect("all nodes in the HyperAST should have a language marker");
        crate::store::nodes::LangId {
            id: m.0.id,
            #[cfg(debug_assertions)]
            name: m.0.name,
        }
    }
}

impl<T, P: Policy> crate::types::WithStats for HashedNodeRef<'_, T, P> {
    fn size(&self) -> usize {
        self.get::<compo::Size>()
            .and_then(|x| x.0.to_usize())
            .unwrap_or(1)
    }

    fn height(&self) -> usize {
        self.get::<compo::Height>()
            .and_then(|x| x.0.to_usize())
            .unwrap_or(1)
    }

    fn line_count(&self) -> usize {
        self.get::<compo::LineCount>()
            .and_then(|x| x.0.to_usize())
            .unwrap_or(0)
    }
}

impl<T, P: Policy> HashedNodeRef<'_, T, P> {
    pub fn size_no_spaces(&self) -> usize {
        self.get::<compo::SizeNoSpaces>()
            .and_then(|x| x.0.to_usize())
            .unwrap_or(1)
    }
}

impl<T, P: Policy> crate::types::WithSerialization for HashedNodeRef<'_, T, P> {
    fn try_bytes_len(&self) -> Option<usize> {
        self.get::<compo::BytesLen>()
            .map(|x| x.0.to_usize().unwrap())
    }
}

impl<T, P: Policy> crate::types::WithPrecompQueries for HashedNodeRef<'_, T, P> {
    fn wont_match_given_precomputed_queries(&self, needed: u16) -> bool {
        if needed == 0 {
            return false;
        }
        let Some(v) = self.get::<compo::Precomp<u16>>() else {
            return self.0.has::<compo::PrecompFlag>();
        };
        v.0 & needed != needed
    }
}

impl<T: crate::types::NodeId<IdN = NodeIdentifier>, P: Policy> crate::types::WithRoles
    for HashedNodeRef<'_, T, P>
{
    /// Actually `at` works as a structural offset when hidden children can hold fields.
    fn role_at<Role: 'static + Copy + Sync + Send>(&self, at: u16) -> Option<Role> {
        let r = &self.get::<compo::Roles<Role>>()?.0;
        let ro = self.get::<compo::RoleOffsets>()?;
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
        let r = &self.get::<compo::Roles<Role>>()?.0;
        let ro = self.get::<compo::RoleOffsets>()?;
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

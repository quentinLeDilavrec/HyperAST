use hecs::Component;
use num::ToPrimitive as _;

use crate::compat::DefaultHashBuilder;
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
pub struct NodeStoreInner {
    #[cfg(feature = "subtree-stats")]
    stats: crate::store::nodes::NodeStoreStats,
    internal: hecs::World,
    hasher: DefaultHashBuilder,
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
            .entity(*id)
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
        (*self).resolve(id)
    }
}

impl NodeStoreInner {
    pub fn len(&self) -> usize {
        self.internal.len() as usize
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
            let r = eq(backend.entity(*symbol).unwrap());
            r
        });
        PendingInsert(entry, (hash, &mut self.inner))
    }

    pub fn insert_after_prepare<T>(
        PreparedVacant(vacant, (hash, inner)): PreparedVacant<'_>,
        components: T,
    ) -> hecs::Entity
    where
        T: hecs::DynamicBundle,
    {
        let symbol = inner.internal.spawn(components);
        Self::finish_insert(vacant, hash, inner, symbol)
    }

    /// uses the dyn builder see [`super::dyn_builder::EntityBuilder`]
    pub fn insert_built_after_prepare(
        PreparedVacant(vacant, (hash, inner)): PreparedVacant<'_>,
        components: super::dyn_builder::BuiltEntity,
    ) -> hecs::Entity {
        let symbol = components.spawn(&mut inner.internal);
        Self::finish_insert(vacant, hash, inner, symbol)
    }

    fn finish_insert(
        vacant: crate::compat::hash_map::RawVacantEntryMut<'_, hecs::Entity, (), ()>,
        hash: u64,
        inner: &NodeStoreInner,
        symbol: hecs::Entity,
    ) -> hecs::Entity {
        let hasher = |id: &hecs::Entity| {
            let node: HashedNodeRef<'_, NodeIdentifier> = inner
                .internal
                .entity(*id)
                .map(|x| HashedNodeRef::new(x))
                .unwrap();
            make_hash(&inner.hasher, &node)
        };
        *vacant.insert_with_hasher(hash, symbol, (), hasher).0
    }
}

/// A dedup slot that is known to be vacant, see [`PendingInsert::vacant`]
pub struct PreparedVacant<'a>(
    pub crate::compat::hash_map::RawVacantEntryMut<'a, hecs::Entity, (), ()>,
    pub (u64, &'a mut NodeStoreInner),
);

impl<'a> PreparedVacant<'a> {
    pub fn insert_built(self, components: super::dyn_builder::BuiltEntity) -> hecs::Entity {
        NodeStore::insert_built_after_prepare(self, components)
    }
}

pub struct PendingInsert<'a>(
    crate::compat::hash_map::RawEntryMut<'a, hecs::Entity, (), ()>,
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
        (self.1.1.internal.entity(id))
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
        if get::<K>(&x) != Some(kind) {
            return false;
        }
        if get::<L>(&x) != label_id {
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
        1 => get::<compo::CS0<I, 1>>(&x).is_some_and(|cs| cs.0[..] == *children),
        2 => get::<compo::CS0<I, 2>>(&x).is_some_and(|cs| cs.0[..] == *children),
        _ => get::<compo::CS<I>>(&x).is_some_and(|cs| *cs.0 == *children),
    }
}

#[inline]
pub fn eq_space<'a, K, L>(kind: &'a K, label_id: &'a L) -> impl Fn(EntryRef) -> bool + 'a
where
    K: Eq + Copy + Component,
    L: Eq + Copy + Component,
{
    move |x: EntryRef| get::<K>(&x) == Some(kind) && get::<L>(&x) == Some(label_id)
}

// ------------dyn_builder---------

impl nodes::GatherAttrErazed for hecs::EntityBuilder {
    fn add<T: nodes::Compo>(&mut self, component: T) -> &mut Self {
        hecs::EntityBuilder::add(self, component)
    }
}

// ------------elem.rs------------

pub type NodeIdentifier = hecs::Entity;

pub type EntryRef<'a> = hecs::EntityRef<'a>;

/// Borrows a component from an entity.
///
/// `hecs` only hands out guards doing runtime borrow-checking,
/// but the `HyperAST` traits return plain references.
/// The guard is released right away and the reference is tied to the `EntryRef`.
///
/// This is sound as long as nothing mutates components through a shared reference to the world,
/// which this backend never does: nodes are immutable once inserted,
/// and insertion needs `&mut World` that cannot coexist with a live [`EntryRef`].
fn get<'s, T: Component>(e: &'s EntryRef<'_>) -> Option<&'s T> {
    let guard = e.get::<&T>()?;
    let ptr: *const T = &*guard;
    drop(guard);
    // SAFETY: see above, the component lives as long as the world borrowed by `e`
    Some(unsafe { &*ptr })
}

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

    /// Borrows a component of the node, if present.
    pub fn get<C: Component>(&self) -> Option<&C> {
        get(&self.0)
    }
}

impl<Id> PartialEq for HashedNodeRef<'_, Id> {
    fn eq(&self, other: &Self) -> bool {
        self.0.entity() == other.0.entity()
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
        f.debug_tuple("hecs::HashedNodeRef")
            .field(&self.0.entity())
            .finish()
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
    fn unerase_ref<T: 'static + Send + Sync>(&self, tid: std::any::TypeId) -> Option<&T> {
        if tid == std::any::TypeId::of::<T>() {
            self.get()
        } else {
            None
        }
    }
}

impl<'a, T> crate::types::Labeled for HashedNodeRef<'a, T> {
    type Label = LabelIdentifier;

    fn get_label_unchecked(&self) -> &LabelIdentifier {
        self.get::<LabelIdentifier>()
            .expect("check with self.has_label()")
    }

    fn try_get_label(&self) -> Option<&Self::Label> {
        self.get::<LabelIdentifier>()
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
        self.0.has::<LabelIdentifier>()
    }
}

// ------------more.rs------------

impl<'a, T> crate::types::WithHashs for HashedNodeRef<'a, T> {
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

impl<Id> crate::store::nodes::PolyglotHolder for HashedNodeRef<'_, Id> {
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

impl<T> crate::types::WithStats for HashedNodeRef<'_, T> {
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

impl<T> HashedNodeRef<'_, T> {
    pub fn size_no_spaces(&self) -> usize {
        self.get::<compo::SizeNoSpaces>()
            .and_then(|x| x.0.to_usize())
            .unwrap_or(1)
    }
}

impl<T> crate::types::WithSerialization for HashedNodeRef<'_, T> {
    fn try_bytes_len(&self) -> Option<usize> {
        self.get::<compo::BytesLen>()
            .map(|x| x.0.to_usize().unwrap())
    }
}

impl<T> crate::types::WithPrecompQueries for HashedNodeRef<'_, T> {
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

impl<T: crate::types::NodeId<IdN = NodeIdentifier>> crate::types::WithRoles
    for HashedNodeRef<'_, T>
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

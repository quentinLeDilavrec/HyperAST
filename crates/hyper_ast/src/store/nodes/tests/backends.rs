//! The per-backend glue: how to insert a node (with dedup) and how to read some of its metadata.
//!
//! Everything else in the tests is backend agnostic and goes through the [`HyperAST`] trait.
//!
//! NOTE `bevy_ecs` and `legion` are deliberately aliased to avoid shadowing the external crates,
//! the derive macros of the former rely on its name.
//!
//! [`HyperAST`]: crate::types::HyperAST

use crate::hashed::{
    HashesBuilder, IndexingHashBuilder, MetaDataHashsBuilder, NodeHashs, SyntaxNodeHashs,
    SyntaxNodeHashsKinds,
};
use crate::store::SimpleStores;
use crate::store::defaults::LabelIdentifier;
use crate::store::nodes::compo::{self, CS, CS0};
use crate::store::nodes::{
    append_only as append_store, bevy_ecs as bevy_store, boxed_components as boxed_store,
    legion as legion_store,
};
use crate::test_utils::simple_tree::{TStore, Ty};
use crate::types::{LabelStore, WithHashs, WithStats};

use super::Spec;

/// Children are stored as `CS0<_, 1>`, `CS0<_, 2>` or `CS`, like the generators do
/// (and `eq_node` must handle all of them).
fn add_children<B, I>(b: &mut B, cs: &[I])
where
    B: crate::store::nodes::GatherAttrErazed,
    I: 'static + Copy + Eq + Send + Sync,
    CS<I>: crate::store::nodes::Compo,
    CS0<I, 1>: crate::store::nodes::Compo,
    CS0<I, 2>: crate::store::nodes::Compo,
{
    match cs {
        [] => {}
        [a] => {
            b.add(CS0::<_, 1>([*a]));
        }
        [a, c] => {
            b.add(CS0::<_, 2>([*a, *c]));
        }
        cs => {
            b.add(CS(cs.to_vec().into_boxed_slice()));
        }
    }
}

/// Language marker shared by all the nodes built in tests.
#[derive(Clone, Copy, ::bevy_ecs::component::Component)]
pub struct TestLang;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Meta {
    pub size: u32,
    pub height: u32,
    pub hashs: SyntaxNodeHashs<u32>,
}

fn meta_of<N>(n: &N) -> Meta
where
    N: WithStats + WithHashs<HK = SyntaxNodeHashsKinds, HP = u32>,
{
    Meta {
        size: n.size() as u32,
        height: n.height() as u32,
        hashs: SyntaxNodeHashs {
            structt: n.hash(SyntaxNodeHashsKinds::Struct),
            label: n.hash(SyntaxNodeHashsKinds::Label),
            syntax: n.hash(SyntaxNodeHashsKinds::Syntax),
        },
    }
}

pub trait Backend: Default {
    type Id: Copy + Eq + std::fmt::Debug + std::hash::Hash;
    fn intern_label(&mut self, l: &str) -> LabelIdentifier;
    /// read the derived data of an already inserted node
    fn meta(&self, id: Self::Id) -> Meta;
    /// insert a node, or returns the existing one if there is already an equivalent
    fn insert(
        &mut self,
        ty: Ty,
        label: Option<LabelIdentifier>,
        cs: &[Self::Id],
        meta: &Meta,
    ) -> Self::Id;
}

/// Inserts `spec` bottom-up, computing the derived data from the children.
pub fn build<B: Backend>(b: &mut B, spec: &Spec) -> B::Id {
    let cs: Vec<_> = spec.cs.iter().map(|c| build(b, c)).collect();
    let label = spec.label.map(|l| b.intern_label(l));

    let mut acc = SyntaxNodeHashs::<u32>::default();
    let mut size = 0;
    let mut height = 0;
    for c in &cs {
        let m = b.meta(*c);
        acc.acc(&m.hashs);
        size += m.size;
        height = height.max(m.height);
    }
    let size = size + 1;
    let height = height + 1;

    let ty = Ty(spec.ty);
    let hashs = <HashesBuilder<SyntaxNodeHashs<u32>> as IndexingHashBuilder<_>>::new(
        acc, ty, spec.label, size,
    )
    .build();
    b.insert(
        ty,
        label,
        &cs,
        &Meta {
            size,
            height,
            hashs,
        },
    )
}

// ---------------- legion

pub type LegionStores = SimpleStores<TStore, legion_store::NodeStore>;
pub type BevyStores = SimpleStores<TStore, bevy_store::NodeStore>;

pub struct Legion(pub LegionStores);

impl Default for Legion {
    fn default() -> Self {
        Self(SimpleStores {
            label_store: Default::default(),
            node_store: Default::default(),
            type_store: std::marker::PhantomData,
        })
    }
}

impl Backend for Legion {
    type Id = legion::Entity;

    fn intern_label(&mut self, l: &str) -> LabelIdentifier {
        self.0.label_store.get_or_insert(l)
    }

    fn meta(&self, id: Self::Id) -> Meta {
        meta_of(&self.0.node_store.resolve(id))
    }

    fn insert(
        &mut self,
        ty: Ty,
        label: Option<LabelIdentifier>,
        cs: &[Self::Id],
        meta: &Meta,
    ) -> Self::Id {
        let eq = legion_store::eq_node(&ty, label.as_ref(), cs);
        let pending = self.0.node_store.prepare_insertion(&meta.hashs.syntax, eq);
        if let Some(id) = pending.occupied_id() {
            return id;
        }
        let mut b = legion_store::dyn_builder::EntityBuilder::with_lang(TestLang);
        b.add(ty);
        if let Some(l) = label {
            b.add(l);
        }
        // follows the representation expected by `legion_store::eq_node`
        match cs {
            [] => {}
            [a] => {
                b.add(CS0::<_, 1>([*a]));
            }
            [a, c] => {
                b.add(CS0::<_, 2>([*a, *c]));
            }
            cs => {
                b.add(CS(cs.to_vec().into_boxed_slice()));
            }
        }
        b.add(compo::Size(meta.size));
        b.add(compo::Height(meta.height));
        b.add(meta.hashs);
        legion_store::NodeStore::insert_built_after_prepare(pending.vacant(), b.build())
    }
}

// ---------------- bevy_ecs

pub struct Bevy(pub BevyStores);

impl Default for Bevy {
    fn default() -> Self {
        Self(SimpleStores {
            label_store: Default::default(),
            node_store: Default::default(),
            type_store: std::marker::PhantomData,
        })
    }
}

impl Backend for Bevy {
    type Id = ::bevy_ecs::entity::Entity;

    fn intern_label(&mut self, l: &str) -> LabelIdentifier {
        self.0.label_store.get_or_insert(l)
    }

    fn meta(&self, id: Self::Id) -> Meta {
        meta_of(&crate::types::lending::NodeStore::resolve(
            &self.0.node_store,
            &id,
        ))
    }

    fn insert(
        &mut self,
        ty: Ty,
        label: Option<LabelIdentifier>,
        cs: &[Self::Id],
        meta: &Meta,
    ) -> Self::Id {
        let eq = bevy_store::eq_node(&ty, label.as_ref(), cs);
        let pending = self.0.node_store.prepare_insertion(&meta.hashs.syntax, eq);
        if let Some(id) = pending.occupied_id() {
            return id;
        }
        let mut b = bevy_store::dyn_builder::EntityBuilder::with_lang(TestLang);
        b.add(ty);
        if let Some(l) = label {
            b.add(l);
        }
        add_children(&mut b, cs);
        b.add(compo::Size(meta.size));
        b.add(compo::Height(meta.height));
        b.add(meta.hashs);
        pending.vacant().insert_built(b.build())
    }
}

// ---------------- hecs

#[cfg(feature = "hecs")]
pub use hecs_impl::*;

#[cfg(feature = "hecs")]
mod hecs_impl {
    use super::*;
    use crate::store::nodes::hecs as hecs_store;

    pub type HecsStores = SimpleStores<TStore, hecs_store::NodeStore>;

    pub struct Hecs(pub HecsStores);

    impl Default for Hecs {
        fn default() -> Self {
            Self(SimpleStores {
                label_store: Default::default(),
                node_store: Default::default(),
                type_store: std::marker::PhantomData,
            })
        }
    }

    impl Backend for Hecs {
        type Id = ::hecs::Entity;

        fn intern_label(&mut self, l: &str) -> LabelIdentifier {
            self.0.label_store.get_or_insert(l)
        }

        fn meta(&self, id: Self::Id) -> Meta {
            meta_of(&crate::types::lending::NodeStore::resolve(
                &self.0.node_store,
                &id,
            ))
        }

        fn insert(
            &mut self,
            ty: Ty,
            label: Option<LabelIdentifier>,
            cs: &[Self::Id],
            meta: &Meta,
        ) -> Self::Id {
            let eq = hecs_store::eq_node(&ty, label.as_ref(), cs);
            let pending = self.0.node_store.prepare_insertion(&meta.hashs.syntax, eq);
            if let Some(id) = pending.occupied_id() {
                return id;
            }
            let mut b = hecs_store::dyn_builder::EntityBuilder::with_lang(TestLang);
            b.add(ty);
            if let Some(l) = label {
                b.add(l);
            }
            add_children(&mut b, cs);
            b.add(compo::Size(meta.size));
            b.add(compo::Height(meta.height));
            b.add(meta.hashs);
            pending.vacant().insert_built(b.build())
        }
    }
}

// ---------------- boxed_components

pub type BoxedStores = SimpleStores<TStore, boxed_store::NodeStore>;

pub struct Boxed(pub BoxedStores);

impl Default for Boxed {
    fn default() -> Self {
        Self(SimpleStores {
            label_store: Default::default(),
            node_store: Default::default(),
            type_store: std::marker::PhantomData,
        })
    }
}

impl Backend for Boxed {
    type Id = boxed_store::NodeIdentifier;

    fn intern_label(&mut self, l: &str) -> LabelIdentifier {
        self.0.label_store.get_or_insert(l)
    }

    fn meta(&self, id: Self::Id) -> Meta {
        meta_of(&crate::types::lending::NodeStore::resolve(
            &self.0.node_store,
            &id,
        ))
    }

    fn insert(
        &mut self,
        ty: Ty,
        label: Option<LabelIdentifier>,
        cs: &[Self::Id],
        meta: &Meta,
    ) -> Self::Id {
        let eq = boxed_store::eq_node(&ty, label.as_ref(), cs);
        let pending = self.0.node_store.prepare_insertion(&meta.hashs.syntax, eq);
        if let Some(id) = pending.occupied_id() {
            return id;
        }
        let mut b = boxed_store::dyn_builder::EntityBuilder::with_lang(TestLang);
        b.add(ty);
        if let Some(l) = label {
            b.add(l);
        }
        add_children(&mut b, cs);
        b.add(compo::Size(meta.size));
        b.add(compo::Height(meta.height));
        b.add(meta.hashs);
        pending.vacant().insert_built(b.build())
    }
}

// ---------------- append_only

pub type AppendStores<P> = SimpleStores<TStore, append_store::NodeStore<P>>;

pub struct Append<P: append_store::Policy>(pub AppendStores<P>);

impl<P: append_store::Policy> Default for Append<P> {
    fn default() -> Self {
        Self(SimpleStores {
            label_store: Default::default(),
            node_store: Default::default(),
            type_store: std::marker::PhantomData,
        })
    }
}

impl<P: append_store::Policy> Backend for Append<P> {
    type Id = append_store::NodeIdentifier;

    fn intern_label(&mut self, l: &str) -> LabelIdentifier {
        self.0.label_store.get_or_insert(l)
    }

    fn meta(&self, id: Self::Id) -> Meta {
        meta_of(&crate::types::lending::NodeStore::resolve(
            &self.0.node_store,
            &id,
        ))
    }

    fn insert(
        &mut self,
        ty: Ty,
        label: Option<LabelIdentifier>,
        cs: &[Self::Id],
        meta: &Meta,
    ) -> Self::Id {
        let eq = append_store::eq_node(&ty, label.as_ref(), cs);
        let pending = self.0.node_store.prepare_insertion(&meta.hashs.syntax, eq);
        if let Some(id) = pending.occupied_id() {
            return id;
        }
        let mut b = append_store::dyn_builder::EntityBuilder::<P>::with_lang(TestLang);
        b.add(ty);
        if let Some(l) = label {
            b.add(l);
        }
        add_children(&mut b, cs);
        b.add(compo::Size(meta.size));
        b.add(compo::Height(meta.height));
        b.add(meta.hashs);
        pending.vacant().insert_built(b.build())
    }
}

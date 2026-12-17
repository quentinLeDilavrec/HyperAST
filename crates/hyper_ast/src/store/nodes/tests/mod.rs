//! Backend agnostic tests of the node stores.
//!
//! The same trees are built in several backends (`legion`, `bevy_ecs`, and `hecs` when enabled),
//! then read back **only** through the [`HyperAST`] trait, and the results are compared.
//! Adding a new backend only requires implementing [`backends::Backend`].

use std::collections::HashSet;
use std::fmt::Display;
use std::hash::Hash;

use crate::hashed::SyntaxNodeHashsKinds;
use crate::store::nodes::PolyglotHolder as _;
use crate::types::Labeled as _;
use crate::types::{
    HyperAST, LabelStore, LendT, Tree, TypeStore, WithChildren, WithHashs, WithStats,
};
use num::ToPrimitive as _;

mod backends;
#[cfg(feature = "hecs")]
use backends::Hecs;
use backends::{Append, Backend, Bevy, Boxed, Legion, TestLang, build};

/// Description of a tree, independent of any backend.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Spec {
    ty: u8,
    label: Option<&'static str>,
    cs: Vec<Spec>,
}

fn leaf(ty: u8) -> Spec {
    Spec {
        ty,
        label: None,
        cs: vec![],
    }
}
fn lab(ty: u8, label: &'static str) -> Spec {
    Spec {
        ty,
        label: Some(label),
        cs: vec![],
    }
}
fn node(ty: u8, cs: Vec<Spec>) -> Spec {
    Spec {
        ty,
        label: None,
        cs,
    }
}

impl Spec {
    fn size(&self) -> usize {
        1 + self.cs.iter().map(Spec::size).sum::<usize>()
    }
    fn height(&self) -> usize {
        1 + self.cs.iter().map(Spec::height).max().unwrap_or(0)
    }
    fn subtrees<'a>(&'a self, out: &mut HashSet<&'a Spec>) {
        out.insert(self);
        self.cs.iter().for_each(|c| c.subtrees(out));
    }
}

/// What can be observed of a node (and its descendants) through the [`HyperAST`] trait.
#[derive(Debug, PartialEq, Eq)]
struct Dump {
    ty: String,
    label: Option<String>,
    size: usize,
    height: usize,
    hashs: (u32, u32, u32),
    children: Vec<Dump>,
}

impl Dump {
    /// checks that what was observed is what was described
    fn assert_matches(&self, spec: &Spec) {
        assert_eq!(self.ty, spec.ty.to_string());
        assert_eq!(self.label.as_deref(), spec.label);
        assert_eq!(self.size, spec.size());
        assert_eq!(self.height, spec.height());
        assert_eq!(self.children.len(), spec.cs.len());
        for (d, s) in self.children.iter().zip(&spec.cs) {
            d.assert_matches(s)
        }
    }
}

/// Reads a subtree only through the [`HyperAST`] trait,
/// while checking that the different accessors are coherent.
fn dump<HAST>(hast: &HAST, id: &HAST::IdN) -> Dump
where
    HAST: HyperAST,
    for<'t> LendT<'t, HAST>: WithStats + WithHashs<HK = SyntaxNodeHashsKinds, HP = u32>,
    <HAST::TS as TypeStore>::Ty: Display,
{
    let n = hast.resolve(id);
    assert!(n.lang_id().is::<TestLang>());

    let ty = hast.resolve_type(id).to_string();
    let label = n
        .try_get_label()
        .map(|l| hast.label_store().resolve(l).to_string());
    assert_eq!(n.has_label(), label.is_some());

    let cs: Vec<HAST::IdN> = n.children().map_or(vec![], |cs| cs.collect());
    assert_eq!(n.has_children(), !cs.is_empty());
    assert_eq!(n.child_count().to_usize().unwrap(), cs.len());
    for (i, c) in cs.iter().enumerate() {
        assert_eq!(n.child(&num::cast(i).unwrap()).as_ref(), Some(c));
        let j = cs.len() - 1 - i;
        assert_eq!(n.child_rev(&num::cast(i).unwrap()).as_ref(), Some(&cs[j]));
    }
    assert_eq!(n.child(&num::cast(cs.len()).unwrap()), None);
    assert_eq!(n.child_rev(&num::cast(cs.len()).unwrap()), None);

    let children: Vec<_> = cs.iter().map(|c| dump(hast, c)).collect();
    assert_eq!(n.size(), 1 + children.iter().map(|c| c.size).sum::<usize>());
    Dump {
        ty,
        label,
        size: n.size(),
        height: n.height(),
        hashs: (
            n.hash(SyntaxNodeHashsKinds::Struct),
            n.hash(SyntaxNodeHashsKinds::Label),
            n.hash(SyntaxNodeHashsKinds::Syntax),
        ),
        children,
    }
}

/// The identifiers of all the distinct subtrees
fn distinct<HAST>(hast: &HAST, id: &HAST::IdN, out: &mut HashSet<HAST::IdN>)
where
    HAST: HyperAST,
    HAST::IdN: Hash,
{
    if !out.insert(id.clone()) {
        return;
    }
    let cs: Vec<_> = hast
        .resolve(id)
        .children()
        .map_or(vec![], |cs| cs.collect());
    cs.iter().for_each(|c| distinct(hast, c, out));
}

fn check_backend<B: Backend, HAST>(b: &mut B, stores: impl Fn(&B) -> &HAST, spec: &Spec) -> Dump
where
    HAST: HyperAST<IdN = B::Id>,
    for<'t> LendT<'t, HAST>: WithStats + WithHashs<HK = SyntaxNodeHashsKinds, HP = u32>,
    <HAST::TS as TypeStore>::Ty: Display,
{
    let id = build(b, spec);
    let d = dump(stores(b), &id);
    d.assert_matches(spec);

    // identical subtrees must be shared
    let mut expected = HashSet::new();
    spec.subtrees(&mut expected);
    let mut ids = HashSet::new();
    distinct(stores(b), &id, &mut ids);
    assert_eq!(ids.len(), expected.len(), "deduplication");

    // inserting again must not create anything
    assert_eq!(build(b, spec), id, "idempotent insertion");
    d
}

/// Builds `spec` in all the backends, and checks they are observationally equivalent.
fn check(spec: Spec) {
    let l = check_backend(&mut Legion::default(), |b| &b.0, &spec);
    let b = check_backend(&mut Bevy::default(), |b| &b.0, &spec);
    assert_eq!(l, b, "legion and bevy_ecs disagree");
    let x = check_backend(&mut Boxed::default(), |b| &b.0, &spec);
    assert_eq!(l, x, "legion and boxed_components disagree");
    use crate::store::nodes::append_only::storage as policy;
    let ao = check_backend(&mut Append::<policy::VecPolicy>::default(), |b| &b.0, &spec);
    assert_eq!(l, ao, "legion and append_only/vec disagree");
    let ao = check_backend(&mut Append::<policy::RawPolicy>::default(), |b| &b.0, &spec);
    assert_eq!(l, ao, "legion and append_only/raw disagree");
    let ao = check_backend(
        &mut Append::<policy::PackedPolicy>::default(),
        |b| &b.0,
        &spec,
    );
    assert_eq!(l, ao, "legion and append_only/packed disagree");
    let ao = check_backend(
        &mut Append::<policy::PlainPolicy>::default(),
        |b| &b.0,
        &spec,
    );
    assert_eq!(l, ao, "legion and append_only/plain disagree");
    let ao = check_backend(
        &mut Append::<policy::InterleavedPolicy>::default(),
        |b| &b.0,
        &spec,
    );
    assert_eq!(l, ao, "legion and append_only/interleaved disagree");
    #[cfg(feature = "hecs")]
    {
        let h = check_backend(&mut Hecs::default(), |b| &b.0, &spec);
        assert_eq!(l, h, "legion and hecs disagree");
    }
}

#[test]
fn single_leaf() {
    check(leaf(1));
    check(lab(2, "x"));
}

#[test]
fn one_and_two_children() {
    check(node(1, vec![leaf(2)]));
    check(node(1, vec![leaf(2), lab(3, "a")]));
}

#[test]
fn many_children() {
    check(node(
        1,
        vec![leaf(2), lab(3, "a"), leaf(4), lab(3, "b"), leaf(5)],
    ));
}

#[test]
fn deep_chain() {
    let mut t = lab(2, "bottom");
    for i in 0..50 {
        t = node(3 + i % 5, vec![t]);
    }
    check(t);
}

#[test]
fn same_label_different_type_are_distinct() {
    check(node(
        1,
        vec![lab(2, "x"), lab(3, "x"), lab(2, "y"), leaf(2)],
    ));
}

#[test]
fn duplicated_subtrees_are_shared() {
    // mirrors `BIN_DUP` of the bevy_ecs experiments
    let x = || lab(10, "x");
    check(node(
        1,
        vec![
            node(4, vec![x(), leaf(5), x()]),
            node(4, vec![x(), leaf(5), x()]),
            x(),
        ],
    ));
}

/// Enough nodes to force the dedup tables to grow (and rehash), which goes through
/// the hashing of already inserted nodes.
#[test]
fn growth() {
    let labels: Vec<&'static str> = (0..3000)
        .map(|i| &*Box::leak(format!("label{i}").into_boxed_str()))
        .collect();
    let cs = labels
        .iter()
        .enumerate()
        .map(|(i, l)| node(1 + (i % 7) as u8, vec![lab(20, l), leaf(30)]))
        .collect();
    check(node(0, cs));
}

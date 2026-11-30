//! Tests shared by the script generators:
//! [`crate::actions::script_generator`] (actions on node ids)
//! and [`crate::actions::script_generator_paths`] (actions on paths).
//!
//! The two represent actions differently, so what they emit is reduced to a [`Summary`],
//! the set of things the script does, independent of the representation.
//!
//! Each scenario (two trees and mappings between them) is run on each generator, and
//! - the summary is checked against what the trees and mappings imply by themselves (see [`check_spec`]),
//!   e.g., exactly the nodes of `dst` that are not mapped are inserted;
//! - the two generators are compared: they implement the same algorithm, thus they should do
//!   exactly the same things, at the same positions (see `agree`).
//!
//! Applying the script on `src` to get `dst` is not part of this, as `script_generator` has no way to
//! apply its actions, see [`crate::tests::apply_actions_tests`] and
//! [`crate::tests::generator_property_tests`] for the other generator.

use std::collections::BTreeSet;
use std::panic::{AssertUnwindSafe, catch_unwind};

use hyperast::store::SimpleStores;
use hyperast::test_utils::simple_tree::{LS, NS, SimpleTree, Tree, vpair_to_stores};
use hyperast::types::{DecompressedFrom, Labeled, NodeStore};

use crate::actions::action_vec::ActionsVec;
use crate::actions::script_generator as v1;
use crate::actions::script_generator_paths as v2;
use crate::actions::script_generator_paths::{Act, SimpleAction};
use crate::decompressed_tree_store::bfs_wrapper::SimpleBfsMapper;
use crate::decompressed_tree_store::{
    CompletePostOrder, DecompressedWithParent, ShallowDecompressedTreeStore,
};
use crate::mappings::{DefaultMappingStore, MappingStore, MonoMappingStore};
use crate::matchers::Decompressible;
use crate::tests::examples::{example_action, example_action2, example_gt_java_code};
use crate::tests::simple_examples::*;
use crate::tests::tree;
use crate::tree::tree_path::CompressedTreePath;

type ST = SimpleTree<u8>;
type Stores = SimpleStores<hyperast::test_utils::simple_tree::TStore, NS<Tree>, LS<u16>>;
type Path = Vec<u8>;
type Dec<'a> = Decompressible<&'a Stores, CompletePostOrder<u16, u16>>;
type Bfs<'a> = SimpleBfsMapper<'a, u16, Dec<'a>, &'a Dec<'a>>;
type Action = SimpleAction<u16, CompressedTreePath<u8>, u16>;

/// Two trees, and mappings between them.
pub(crate) struct Scenario {
    pub name: &'static str,
    pub pair: (ST, ST),
    /// pairs of paths, (in `src`, in `dst`)
    pub mappings: Vec<(Path, Path)>,
    /// number of actions of each kind, if known from somewhere else than from the generators
    pub counts: Option<Counts>,
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub(crate) struct Counts {
    pub inserted: usize,
    pub unmapped_src: usize,
    pub updated: usize,
    pub moved: usize,
}

fn scenario(name: &'static str, pair: (ST, ST), mappings: &[(&[u8], &[u8])]) -> Scenario {
    Scenario {
        name,
        pair,
        mappings: mappings
            .iter()
            .map(|(s, d)| (s.to_vec(), d.to_vec()))
            .collect(),
        counts: None,
    }
}

/// What is needed from the trees to run a generator.
struct Env<'a> {
    stores: &'a Stores,
    src: &'a Dec<'a>,
    dst: &'a Dec<'a>,
    dst_bfs: &'a Bfs<'a>,
    ms: DefaultMappingStore<u16>,
}

fn with_env<R>(s: &Scenario, f: impl FnOnce(&Env<'_>) -> R) -> R {
    let (stores, src, dst) = vpair_to_stores((s.pair.0.clone(), s.pair.1.clone()));
    let src_arena = Decompressible::<_, CompletePostOrder<_, u16>>::decompress(&stores, &src);
    let dst_arena = Decompressible::<_, CompletePostOrder<_, u16>>::decompress(&stores, &dst);
    let mut ms = DefaultMappingStore::default();
    ms.topit(src_arena.len(), dst_arena.len());
    let (src_root, dst_root) = (src_arena.root(), dst_arena.root());
    for (a, b) in &s.mappings {
        ms.link(src_arena.child(&src_root, a), dst_arena.child(&dst_root, b));
    }
    let dst_bfs: Bfs<'_> = SimpleBfsMapper::make(&dst_arena);
    let env = Env {
        stores: &stores,
        src: &src_arena,
        dst: &dst_arena,
        dst_bfs: &dst_bfs,
        ms,
    };
    f(&env)
}

fn src_ids(env: &Env) -> impl Iterator<Item = u16> + use<> {
    0..env.src.len() as u16
}

fn dst_ids(env: &Env) -> impl Iterator<Item = u16> + use<> {
    0..env.dst.len() as u16
}

fn path_src(env: &Env, id: u16) -> Path {
    env.src.path(&env.src.root(), &id)
}

fn path_dst(env: &Env, id: u16) -> Path {
    env.dst.path(&env.dst.root(), &id)
}

fn parent_path(p: &Path) -> Option<Path> {
    (!p.is_empty()).then(|| p[..p.len() - 1].to_vec())
}

fn label(env: &Env, d: &Dec, id: u16) -> Option<u16> {
    let n = d.original(&id);
    env.stores.node_store.resolve(&n).try_get_label().copied()
}

/// What a script does, independent of the representation of actions.
///
/// Nodes of `src` are identified by their path in `src`, the ones of `dst` by their path in `dst`.
/// Positions (`k`) are the ones in the middle tree where actions are applied one after the other,
/// there is none when the node is a root.
#[derive(Debug, Default)]
pub(crate) struct Summary {
    /// (path of the parent in `dst`, inserted subtree, position)
    inserted: Vec<(Option<Path>, u16, Option<u8>)>,
    /// as emitted, a generator can delete a whole subtree with a single action
    deleted_emitted: Vec<Path>,
    /// (node in `src`, new label)
    updated: Vec<(Path, u16)>,
    /// (node in `src`, position)
    moved: Vec<(Path, Option<u8>)>,
}

/// What can be compared between generators.
#[derive(Debug, PartialEq, Eq)]
struct Normalized {
    inserted: Vec<(Option<Path>, u16, Option<u8>)>,
    deleted: Vec<Path>,
    updated: Vec<(Path, u16)>,
    moved: Vec<(Path, Option<u8>)>,
}

impl Summary {
    /// All the nodes that are deleted, even the ones deleted with an ancestor.
    fn deleted(&self, env: &Env) -> Vec<Path> {
        let emitted: BTreeSet<&Path> = self.deleted_emitted.iter().collect();
        let mut r: Vec<Path> = src_ids(env)
            .map(|id| path_src(env, id))
            .filter(|p| (0..=p.len()).any(|n| emitted.contains(&p[..n].to_vec())))
            .collect();
        r.sort();
        r
    }

    fn normalized(&self, env: &Env) -> Normalized {
        let mut n = Normalized {
            inserted: self.inserted.clone(),
            deleted: self.deleted(env),
            updated: self.updated.clone(),
            moved: self.moved.clone(),
        };
        n.inserted.sort();
        n.updated.sort();
        n.moved.sort();
        n
    }
}

/// A script generator, whatever its actions are.
trait Generator {
    const NAME: &'static str;
    /// `Err` if the generator panics or refuses the mappings
    fn summary(env: &Env) -> Result<Summary, String>;
}

struct V1;
struct V2;

fn catching<R>(f: impl FnOnce() -> R) -> Result<R, String> {
    catch_unwind(AssertUnwindSafe(f)).map_err(|e| {
        let msg = e
            .downcast_ref::<String>()
            .map(|s| s.as_str())
            .or_else(|| e.downcast_ref::<&str>().copied())
            .unwrap_or("?");
        format!("the generator panicked: {msg}")
    })
}

impl Generator for V2 {
    const NAME: &'static str = "script_generator_paths";

    fn summary(env: &Env) -> Result<Summary, String> {
        let actions: ActionsVec<Action> = catching(|| {
            v2::ScriptGenerator::_compute_actions(env.stores, env.src, env.dst_bfs, &env.ms)
        })??;
        let mut s = Summary::default();
        // position in the middle tree, none for a root (its path is only the slot of the root)
        let k = |mid: &CompressedTreePath<u8>| {
            let mid: Vec<u8> = mid.iter().collect();
            (mid.len() > 1).then(|| *mid.last().unwrap())
        };
        for a in actions.iter() {
            let ori: Path = a.path.ori.iter().collect();
            match &a.action {
                Act::Insert { sub } => {
                    s.inserted.push((parent_path(&ori), *sub, k(&a.path.mid)));
                }
                Act::Delete {} => s.deleted_emitted.push(ori),
                Act::Update { before, new } => {
                    s.updated.push((before.ori.iter().collect(), *new));
                }
                Act::Move { from } => s.moved.push((from.ori.iter().collect(), k(&a.path.mid))),
                Act::MovUpd { from, new } => {
                    s.updated.push((from.ori.iter().collect(), *new));
                    s.moved.push((from.ori.iter().collect(), k(&a.path.mid)));
                }
            }
        }
        Ok(s)
    }
}

impl Generator for V1 {
    const NAME: &'static str = "script_generator";

    fn summary(env: &Env) -> Result<Summary, String> {
        let actions = catching(|| {
            v1::ScriptGenerator::compute_actions(env.stores, env.src, env.dst_bfs, &env.ms)
        })?;
        let mut s = Summary::default();
        let k = |parent: &Option<u16>, idx: &u8| parent.map(|_| *idx);
        for a in actions.iter() {
            match a {
                v1::SimpleAction::Insert { sub, parent, idx } => {
                    s.inserted
                        .push((parent.map(|p| path_dst(env, p)), *sub, k(parent, idx)))
                }
                v1::SimpleAction::Delete { tree } => s.deleted_emitted.push(path_src(env, *tree)),
                v1::SimpleAction::Update { src, new, .. } => {
                    s.updated.push((path_src(env, *src), *new))
                }
                v1::SimpleAction::Move { sub, parent, idx } => {
                    s.moved.push((path_src(env, *sub), k(parent, idx)))
                }
                v1::SimpleAction::MoveUpdate {
                    sub,
                    parent,
                    idx,
                    new,
                    ..
                } => {
                    s.updated.push((path_src(env, *sub), *new));
                    s.moved.push((path_src(env, *sub), k(parent, idx)));
                }
            }
        }
        Ok(s)
    }
}

/// Checks a summary against what the trees and the mappings imply.
#[track_caller]
fn check_spec(env: &Env, summary: &Summary) {
    // # deletions: exactly the nodes of `src` that are not mapped
    let unmapped: BTreeSet<Path> = src_ids(env)
        .filter(|id| !env.ms.is_src(id))
        .map(|id| path_src(env, id))
        .collect();
    let emitted: BTreeSet<&Path> = summary.deleted_emitted.iter().collect();
    assert_eq!(
        emitted.len(),
        summary.deleted_emitted.len(),
        "a node is deleted twice: {:?}",
        summary.deleted_emitted
    );
    for p in &emitted {
        assert!(unmapped.contains(*p), "a mapped node is deleted: {p:?}");
    }
    for p in &unmapped {
        assert!(
            (0..=p.len()).any(|n| emitted.contains(&p[..n].to_vec())),
            "the node {p:?} is not deleted, deleted: {:?}",
            summary.deleted_emitted
        );
    }

    // # insertions: exactly the nodes of `dst` that are not mapped
    let mut expected: Vec<(Option<Path>, u16)> = dst_ids(env)
        .filter(|id| !env.ms.is_dst(id))
        .map(|x| (parent_path(&path_dst(env, x)), env.dst.original(&x)))
        .collect();
    let mut got: Vec<(Option<Path>, u16)> = (summary.inserted.iter())
        .map(|(p, n, _)| (p.clone(), *n))
        .collect();
    expected.sort();
    got.sort();
    assert_eq!(got, expected, "inserted nodes (parent in dst, subtree)");

    // # updates: exactly the mapped nodes that have a different label
    let mut expected: Vec<(Path, u16)> = vec![];
    for x in dst_ids(env).filter(|x| env.ms.is_dst(x)) {
        let w = env.ms.get_src_unchecked(&x);
        let (lw, lx) = (label(env, env.src, w), label(env, env.dst, x));
        if lw != lx {
            expected.push((path_src(env, w), lx.expect("a label cannot be removed")));
        }
    }
    let mut got = summary.updated.clone();
    expected.sort();
    got.sort();
    assert_eq!(got, expected, "updated nodes (in src, new label)");

    // # moves: at least the mapped nodes that do not have the parent they should
    let moved: BTreeSet<&Path> = summary.moved.iter().map(|(p, _)| p).collect();
    let mapped: BTreeSet<Path> = dst_ids(env)
        .filter(|x| env.ms.is_dst(x))
        .map(|x| path_src(env, env.ms.get_src_unchecked(&x)))
        .collect();
    for p in &moved {
        assert!(
            mapped.contains(*p),
            "a node that is not mapped is moved: {p:?}"
        );
    }
    for x in dst_ids(env).filter(|x| env.ms.is_dst(x)) {
        let w = env.ms.get_src_unchecked(&x);
        let wrong_parent = match (env.src.parent(&w), env.dst.parent(&x)) {
            (None, None) => false,
            (Some(_), None) | (None, Some(_)) => true,
            (Some(pw), Some(py)) => !(env.ms.is_dst(&py) && env.ms.get_src_unchecked(&py) == pw),
        };
        if wrong_parent {
            let p = path_src(env, w);
            assert!(
                moved.contains(&p),
                "{p:?} has a new parent but is not moved"
            );
        }
    }
}

fn counts(env: &Env, summary: &Summary) -> Counts {
    Counts {
        inserted: summary.inserted.len(),
        unmapped_src: summary.deleted(env).len(),
        updated: summary.updated.len(),
        moved: summary.moved.len(),
    }
}

#[track_caller]
fn check<G: Generator>(s: &Scenario) {
    with_env(s, |env| {
        let summary = G::summary(env).unwrap_or_else(|e| panic!("{} on {}: {e}", G::NAME, s.name));
        check_spec(env, &summary);
        if let Some(expected) = s.counts {
            assert_eq!(counts(env, &summary), expected, "{} on {}", G::NAME, s.name);
        }
    })
}

/// The two generators do the same things.
#[track_caller]
fn agree(s: &Scenario) {
    with_env(s, |env| {
        let a = V1::summary(env).unwrap_or_else(|e| panic!("{} on {}: {e}", V1::NAME, s.name));
        let b = V2::summary(env).unwrap_or_else(|e| panic!("{} on {}: {e}", V2::NAME, s.name));
        assert_eq!(
            a.normalized(env),
            b.normalized(env),
            "{} and {} do not agree on {}",
            V1::NAME,
            V2::NAME,
            s.name
        );
    })
}

// # Scenarios

mod scenarios {
    use super::*;

    pub fn no_change() -> Scenario {
        let (a, _) = example_delete_action();
        scenario(
            "no change",
            (a.clone(), a),
            &[
                (&[], &[]),
                (&[0], &[0]),
                (&[0, 0], &[0, 0]),
                (&[1], &[1]),
                (&[1, 0], &[1, 0]),
                (&[1, 1], &[1, 1]),
            ],
        )
    }

    const SIMPLE: &[(&[u8], &[u8])] = &[
        (&[], &[]),
        (&[0], &[0]),
        (&[1], &[1]),
        (&[1, 0], &[1, 0]),
        (&[1, 1], &[1, 1]),
    ];

    pub fn delete() -> Scenario {
        scenario("delete", example_delete_action(), SIMPLE)
    }

    pub fn insert() -> Scenario {
        let (a, b) = example_delete_action();
        scenario("insert", (b, a), SIMPLE)
    }

    pub fn rename() -> Scenario {
        scenario(
            "rename",
            example_rename_action(),
            &[
                (&[], &[]),
                (&[0], &[0]),
                (&[0, 0], &[0, 0]),
                (&[1], &[1]),
                (&[1, 0], &[1, 0]),
                (&[1, 1], &[1, 1]),
            ],
        )
    }

    pub fn mov() -> Scenario {
        scenario(
            "move",
            example_move_action(),
            &[
                (&[], &[]),
                (&[0], &[0]),
                (&[0, 0], &[1, 1]),
                (&[1], &[1]),
                (&[1, 0], &[1, 0]),
                (&[1, 1], &[1, 2]),
            ],
        )
    }

    pub fn subdelete() -> Scenario {
        scenario("subdelete", example_subdelete_action(), SIMPLE)
    }

    pub fn subdelete_and_move() -> Scenario {
        scenario(
            "subdelete and move",
            example_subdelete_action2(),
            &[
                (&[], &[]),
                (&[0], &[0]),
                (&[1], &[1]),
                (&[1, 0], &[1, 0]),
                (&[1, 1], &[1, 1]),
                (&[0, 0], &[1, 2]),
            ],
        )
    }

    /// The example of the tests of GumTree
    pub fn gumtree_example() -> Scenario {
        Scenario {
            counts: Some(Counts {
                // h, x, w, u, v
                inserted: 5,
                // g with its child h, and i
                unmapped_src: 3,
                // the root and f
                updated: 2,
                // e and k
                moved: 2,
            }),
            ..scenario(
                "example of GumTree",
                example_action(),
                &[
                    (&[], &[]),
                    (&[1], &[0]),
                    (&[1, 0], &[0, 0]),
                    (&[1, 1], &[0, 1]),
                    (&[0], &[1, 0]),
                    (&[0, 0], &[1, 0, 0]),
                    (&[4], &[3]),
                    (&[4, 0], &[3, 0, 0, 0]),
                ],
            )
        }
    }

    pub fn gumtree_example2() -> Scenario {
        scenario(
            "example of GumTree, with an additional node",
            example_action2(),
            &[
                (&[], &[]),
                (&[1], &[0]),
                (&[1, 0], &[0, 0]),
                (&[1, 1], &[0, 1]),
                (&[0], &[1, 0]),
                (&[0, 0], &[1, 0, 0]),
                (&[5], &[3]),
                (&[5, 0], &[3, 0, 0, 0]),
            ],
        )
    }

    /// The root of `src` is mapped to a node that is not the root of `dst`.
    pub fn new_root_above() -> Scenario {
        scenario(
            "the root of src is mapped under a new root",
            example_gt_java_code(),
            &[
                (&[], &[0]),
                (&[0], &[0, 0]),
                (&[1], &[0, 1]),
                (&[1, 0], &[0, 1, 0]),
                (&[1, 2], &[0, 1, 2]),
                (&[1, 3], &[0, 1, 3]),
            ],
        )
    }

    pub fn reorder() -> Scenario {
        scenario(
            "reorder",
            (
                tree!(0, "a"; [tree!(0, "b"), tree!(0, "c"), tree!(0, "d")]),
                tree!(0, "a"; [tree!(0, "d"), tree!(0, "b"), tree!(0, "c")]),
            ),
            &[(&[], &[]), (&[0], &[1]), (&[1], &[2]), (&[2], &[0])],
        )
    }

    pub fn reorder_back() -> Scenario {
        scenario(
            "reorder, the last one first",
            (
                tree!(0, "a"; [tree!(0, "b"), tree!(0, "c"), tree!(0, "d")]),
                tree!(0, "a"; [tree!(0, "c"), tree!(0, "d"), tree!(0, "b")]),
            ),
            &[(&[], &[]), (&[0], &[2]), (&[1], &[0]), (&[2], &[1])],
        )
    }

    pub fn move_and_rename() -> Scenario {
        scenario(
            "moved and renamed",
            (
                tree!(0, "a"; [tree!(0, "b"; [tree!(0, "c")]), tree!(0, "d")]),
                tree!(0, "a"; [tree!(0, "b"), tree!(0, "d"; [tree!(0, "C")])]),
            ),
            &[(&[], &[]), (&[0], &[0]), (&[1], &[1]), (&[0, 0], &[1, 0])],
        )
    }

    /// The root of `dst` is mapped to an inner node of `src`.
    pub fn root_mapped_to_inner_node() -> Scenario {
        scenario(
            "the root of dst is an inner node of src",
            (
                tree!(0, "a"; [
                    tree!(1, "b"; [
                        tree!(2, "c")]),
                    tree!(2, "d")]),
                tree!(1, "b"; [
                    tree!(2, "c")]),
            ),
            &[(&[0], &[]), (&[0, 0], &[0])],
        )
    }

    pub fn roots_mapped_across() -> Scenario {
        scenario(
            "roots are mapped to nodes of the other tree",
            (
                tree!(0, "a"; [
                    tree!(0, "b"; [
                        tree!(1, "x")])]),
                tree!(0, "b"; [
                    tree!(0, "a"; [
                        tree!(1, "x")])]),
            ),
            &[(&[], &[0]), (&[0], &[]), (&[0, 0], &[0, 0])],
        )
    }

    pub fn unmapped_roots() -> Scenario {
        scenario(
            "roots are not mapped",
            (
                tree!(0, "a"; [tree!(0, "b")]),
                tree!(0, "z"; [tree!(0, "b")]),
            ),
            &[(&[0], &[0])],
        )
    }

    pub fn nothing_mapped() -> Scenario {
        scenario(
            "nothing is mapped",
            (
                tree!(0, "a"; [tree!(0, "b"), tree!(0, "c")]),
                tree!(1, "x"; [tree!(1, "y")]),
            ),
            &[],
        )
    }
}

/// A scenario is run on each generator, and the generators are compared.
///
/// Some are known to fail on `script_generator`, with the reason after `=>`.
macro_rules! shared_tests {
    ($($name:ident $(=> $v1_bug:literal)?,)*) => {
        mod script_generator_paths {
            use super::*;
            $( #[test] fn $name() { check::<V2>(&scenarios::$name()) } )*
        }
        mod script_generator {
            use super::*;
            $( $(#[ignore = $v1_bug])? #[test] fn $name() { check::<V1>(&scenarios::$name()) } )*
        }
        mod agree {
            use super::*;
            $( $(#[ignore = $v1_bug])? #[test] fn $name() { super::agree(&scenarios::$name()) } )*
        }
    };
}

shared_tests! {
    no_change,
    delete,
    insert,
    rename,
    mov,
    subdelete,
    subdelete_and_move,
    gumtree_example,
    gumtree_example2,
    new_root_above,
    reorder,
    reorder_back => "script_generator does not remove the node from its parent before computing its new position, the position is wrong",
    move_and_rename,
    root_mapped_to_inner_node => "script_generator replaces mid_root with the new root, the old root is never deleted",
    roots_mapped_across,
    unmapped_roots => "script_generator replaces mid_root with the new root, the old root is never deleted",
    nothing_mapped => "script_generator replaces mid_root with the new root, the old root is never deleted",
}

// # Random scenarios

use crate::tests::generator_property_tests::random_case;
use rand::SeedableRng;

fn random_scenarios(
    cases: usize,
    seed: u64,
    crossed_roots: bool,
) -> impl Iterator<Item = Scenario> {
    let mut rng = rand::rngs::StdRng::seed_from_u64(seed);
    (0..cases).map(move |_| {
        let c = random_case(&mut rng, crossed_roots);
        Scenario {
            name: "random",
            pair: (c.src, c.dst),
            mappings: c.mappings,
            counts: None,
        }
    })
}

/// Panics with the description of the first scenarios that fail
#[track_caller]
fn for_all(cases: usize, seed: u64, crossed_roots: bool, f: impl Fn(&Scenario)) {
    let mut failures = vec![];
    for (i, s) in random_scenarios(cases, seed, crossed_roots).enumerate() {
        if catch_unwind(AssertUnwindSafe(|| f(&s))).is_err() {
            failures.push((i, s));
        }
    }
    assert!(
        failures.is_empty(),
        "{} of {cases} random scenarios fail, the first one is the number {}, mappings: {:?}",
        failures.len(),
        failures[0].0,
        failures[0].1.mappings
    );
}

mod random {
    use super::*;
    const CASES: usize = 2000;

    #[test]
    fn script_generator_paths() {
        for_all(CASES, 0x5EED, false, check::<V2>);
    }

    #[test]
    fn script_generator_paths_roots_mapped_to_inner_nodes() {
        for_all(CASES, 0x5EED, true, check::<V2>);
    }

    #[test]
    #[ignore = "script_generator has bugs on the position of moves and on new roots, see the scenarios"]
    fn script_generator() {
        for_all(CASES, 0x5EED, false, check::<V1>);
    }

    #[test]
    #[ignore = "script_generator has bugs on the position of moves and on new roots, see the scenarios"]
    fn agree() {
        for_all(CASES, 0x5EED, false, super::agree);
    }
}

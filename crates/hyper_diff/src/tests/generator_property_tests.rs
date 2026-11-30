//! Property test of the script generator: for random trees and random mappings,
//! applying the generated script on `src` gives `dst`.
//!
//! The nodes of the test store are hash-consed, thus two trees are equal iff they have the same id.
//!
//! Mappings are random but valid: one-to-one and between nodes of the same type.
//! The generator can refuse a mapping (it returns an error, e.g., if a node would move under one
//! of its descendants), then the case is skipped.
//! Everything else must give back `dst`, and neither the generator nor the application
//! should panic.

use std::panic::{AssertUnwindSafe, catch_unwind};

use hyperast::test_utils::simple_tree::{NS, SimpleTree, Tree, vpair_to_stores};
use hyperast::types::DecompressedFrom;
use rand::seq::SliceRandom;
use rand::{Rng, SeedableRng};

use crate::actions::action_vec::{ActionsVec, apply_actions};
use crate::actions::script_generator_paths::{ScriptGenerator, SimpleAction};
use crate::decompressed_tree_store::bfs_wrapper::SimpleBfsMapper;
use crate::decompressed_tree_store::{CompletePostOrder, ShallowDecompressedTreeStore};
use crate::mappings::{DefaultMappingStore, MappingStore};
use crate::matchers::Decompressible;
use crate::tree::tree_path::CompressedTreePath;

type ST = SimpleTree<u8>;
type Action = SimpleAction<u16, CompressedTreePath<u8>, u16>;
type Mpr<'a, HAST> = SimpleBfsMapper<
    'a,
    u16,
    Decompressible<HAST, CompletePostOrder<u16, u16>>,
    &'a Decompressible<HAST, CompletePostOrder<u16, u16>>,
>;

const KINDS: u8 = 3;
const LABELS: [&str; 4] = ["a", "b", "c", "d"];
const MAX_NODES: usize = 9;
const MAX_DEPTH: usize = 3;

/// a node of a generated tree: its path from the root, and its type
type Node = (Vec<u8>, u8);

pub(crate) struct Case {
    pub(crate) src: ST,
    pub(crate) dst: ST,
    pub(crate) src_code: String,
    pub(crate) dst_code: String,
    pub(crate) mappings: Vec<(Vec<u8>, Vec<u8>)>,
}

/// Random tree, every node has a label (a mapped node whose label disappears is not supported).
fn random_tree(rng: &mut impl Rng) -> (ST, String, Vec<Node>) {
    fn build(
        rng: &mut impl Rng,
        budget: &mut usize,
        path: &mut Vec<u8>,
        nodes: &mut Vec<Node>,
        code: &mut String,
    ) -> ST {
        // the roots have the same type, so they can be mapped
        let kind = if path.is_empty() {
            0
        } else {
            rng.random_range(0..KINDS)
        };
        let label = LABELS[rng.random_range(0..LABELS.len())];
        nodes.push((path.clone(), kind));
        code.push_str(&format!("{kind}:{label}"));
        let mut children = vec![];
        if path.len() < MAX_DEPTH && *budget > 0 {
            let n = rng.random_range(0..=3usize).min(*budget);
            *budget -= n;
            if n > 0 {
                code.push('(');
            }
            for i in 0..n {
                if i > 0 {
                    code.push(' ');
                }
                path.push(i as u8);
                children.push(build(rng, budget, path, nodes, code));
                path.pop();
            }
            if n > 0 {
                code.push(')');
            }
        }
        SimpleTree::new(kind, Some(label), children)
    }
    let mut budget = rng.random_range(2..MAX_NODES);
    let (mut nodes, mut code) = (vec![], String::new());
    let tree = build(rng, &mut budget, &mut vec![], &mut nodes, &mut code);
    (tree, code, nodes)
}

pub(crate) fn random_case(rng: &mut impl Rng, crossed_roots: bool) -> Case {
    let (src, src_code, src_nodes) = random_tree(rng);
    let (dst, dst_code, mut dst_nodes) = random_tree(rng);
    // each node of dst is mapped to an unmapped node of src of the same type, with some probability
    let proba = rng.random_range(0.3..1.0);
    dst_nodes.shuffle(rng);
    let mut taken = vec![false; src_nodes.len()];
    let mut mappings = vec![];
    // roots are mapped most of the time
    if rng.random_bool(0.8) {
        taken[0] = true;
        mappings.push((vec![], vec![]));
        dst_nodes.retain(|(p, _)| !p.is_empty());
    }
    for (dst_path, kind) in dst_nodes {
        if !rng.random_bool(proba) {
            continue;
        }
        let candidates: Vec<usize> = (0..src_nodes.len())
            .filter(|i| !taken[*i] && src_nodes[*i].1 == kind)
            // a root is mapped to a root, unless asked otherwise
            .filter(|i| crossed_roots || src_nodes[*i].0.is_empty() == dst_path.is_empty())
            .collect();
        if candidates.is_empty() {
            continue;
        }
        let i = candidates[rng.random_range(0..candidates.len())];
        taken[i] = true;
        mappings.push((src_nodes[i].0.clone(), dst_path));
    }
    Case {
        src,
        dst,
        src_code,
        dst_code,
        mappings,
    }
}

enum Outcome {
    Passed,
    /// the generator refuses the mapping
    Skipped,
    Failed(String),
}

fn run(case: &Case) -> Outcome {
    let (mut stores, src, dst) = vpair_to_stores((case.src.clone(), case.dst.clone()));
    let src_arena = Decompressible::<_, CompletePostOrder<_, u16>>::decompress(&stores, &src);
    let dst_arena = Decompressible::<_, CompletePostOrder<_, u16>>::decompress(&stores, &dst);
    let mut ms = DefaultMappingStore::default();
    ms.topit(src_arena.len(), dst_arena.len());
    let (src_root, dst_root) = (src_arena.root(), dst_arena.root());
    for (s, d) in &case.mappings {
        ms.link(src_arena.child(&src_root, s), dst_arena.child(&dst_root, d));
    }
    let dst_arena: Mpr<_> = SimpleBfsMapper::make(&dst_arena);
    let generated = catch_unwind(AssertUnwindSafe(|| {
        ScriptGenerator::_compute_actions(&stores, &src_arena, &dst_arena, &ms)
    }));
    let actions: ActionsVec<Action> = match generated {
        Err(_) => return Outcome::Failed("the generator panicked".into()),
        Ok(Err(_)) => return Outcome::Skipped,
        Ok(Ok(actions)) => actions,
    };
    let description = format!("{:?}", actions);
    let applied = catch_unwind(AssertUnwindSafe(|| {
        let mut roots = vec![src];
        apply_actions::<Tree, NS<Tree>, _>(actions, &mut roots, &mut stores.node_store);
        *roots.last().unwrap()
    }));
    match applied {
        Err(_) => Outcome::Failed(format!("applying panicked, actions: {description}")),
        Ok(result) if result != dst => {
            Outcome::Failed(format!("wrong result, actions: {description}"))
        }
        Ok(_) => Outcome::Passed,
    }
}

fn describe(i: usize, case: &Case, outcome: &str) -> String {
    format!(
        "case {i}: {outcome}\n  src: {}\n  dst: {}\n  mappings (src -> dst): {:?}",
        case.src_code, case.dst_code, case.mappings
    )
}

struct Summary {
    passed: usize,
    skipped: usize,
    failures: Vec<String>,
}

fn check_random_cases(cases: usize, seed: u64, crossed_roots: bool) -> Summary {
    let mut rng = rand::rngs::StdRng::seed_from_u64(seed);
    let mut summary = Summary {
        passed: 0,
        skipped: 0,
        failures: vec![],
    };
    for i in 0..cases {
        let case = random_case(&mut rng, crossed_roots);
        match run(&case) {
            Outcome::Passed => summary.passed += 1,
            Outcome::Skipped => summary.skipped += 1,
            Outcome::Failed(outcome) => summary.failures.push(describe(i, &case, &outcome)),
        }
    }
    summary
}

impl Summary {
    #[track_caller]
    fn assert_all_passed(&self, cases: usize) {
        assert!(
            self.failures.is_empty(),
            "{} of {cases} cases failed ({} skipped), the first ones:\n{}",
            self.failures.len(),
            self.skipped,
            self.failures[..self.failures.len().min(3)].join("\n")
        );
        assert!(
            self.passed > cases / 2,
            "too many mappings are refused to be meaningful: {} of {cases}",
            self.skipped
        );
    }
}

/// Roots are mapped to each other or not mapped at all.
#[test]
fn generated_scripts_give_the_target_tree() {
    const CASES: usize = 3000;
    check_random_cases(CASES, 0x5C21B7, false).assert_all_passed(CASES);
}

/// Mappings where a root is mapped to a node that is not a root.
///
/// The node mapped to the root of `dst` becomes a new root of the middle tree
/// (after the existing ones), the old root is still there, and is deleted if unmapped.
#[test]
fn generated_scripts_with_roots_mapped_to_inner_nodes() {
    const CASES: usize = 3000;
    check_random_cases(CASES, 0x5C21B7, true).assert_all_passed(CASES);
}

//! Tests of [`apply_actions`]: applying actions on `src` must give back `dst`.
//!
//! Nodes of the test store are hash-consed, thus two trees are equal iff they have the same id.

use hyperast::test_utils::simple_tree::{DisplayTree, LS, NS, Tree, vpair_to_stores};
use hyperast::types::{DecompressedFrom, LabelStore, NodeStore, WithChildren};

use crate::actions::Actions;
use crate::actions::action_vec::{ActionsVec, apply_actions};
use crate::actions::script_generator_paths::{ScriptGenerator, SimpleAction};
use crate::decompressed_tree_store::bfs_wrapper::SimpleBfsMapper;
use crate::decompressed_tree_store::{CompletePostOrder, ShallowDecompressedTreeStore};
use crate::mappings::{DefaultMappingStore, MappingStore};
use crate::matchers::Decompressible;
use crate::tests::examples::{example_action, example_action2};
use crate::tests::script_generator_paths_tests::{
    make_delete, make_insert, make_move, make_move_update, make_update,
};
use crate::tests::tree;
use crate::tree::tree_path::CompressedTreePath;

type Stores = hyperast::store::SimpleStores<TStore, NS<Tree>, LS<u16>>;
type TStore = hyperast::test_utils::simple_tree::TStore;
type P = CompressedTreePath<u8>;
type Action = SimpleAction<u16, P, u16>;
type ST = hyperast::test_utils::simple_tree::SimpleTree<u8>;

const NO: &[u8] = &[];

/// the node of `root` at `path` (offsets of children)
fn at(stores: &Stores, root: u16, path: &[u8]) -> u16 {
    path.iter().fold(root, |n, i| {
        stores
            .node_store
            .resolve(&n)
            .child(i)
            .unwrap_or_else(|| panic!("no child {i}"))
    })
}

fn label(stores: &Stores, l: &str) -> u16 {
    stores
        .label_store
        .get(l)
        .unwrap_or_else(|| panic!("{l} is not a label of the stores"))
}

fn show(stores: &Stores, n: u16) -> String {
    format!(
        "{:?}",
        DisplayTree::new(&stores.label_store, &stores.node_store, n)
    )
}

fn apply(stores: &mut Stores, roots: Vec<u16>, actions: Vec<Action>) -> Vec<u16> {
    let mut roots = roots;
    apply_actions::<Tree, NS<Tree>, _>(ActionsVec(actions), &mut roots, &mut stores.node_store);
    roots
}

#[track_caller]
fn assert_same_tree(stores: &Stores, result: u16, expected: u16) {
    assert!(
        result == expected,
        "applying actions does not give the expected tree\nresult:\n{}\nexpected:\n{}",
        show(stores, result),
        show(stores, expected)
    );
}

/// apply `actions` on the tree `src` and check we get `dst`
#[track_caller]
fn check(pair: (ST, ST), actions: impl FnOnce(&Stores, u16) -> Vec<Action>) {
    let (mut stores, src, dst) = vpair_to_stores(pair);
    let actions = actions(&stores, dst);
    let roots = apply(&mut stores, vec![src], actions);
    for root in &roots {
        eprintln!("{}", show(&stores, *root));
    }
    assert_same_tree(&stores, *roots.last().unwrap(), dst);
}

#[test]
fn insert_leaf() {
    check(
        (
            tree!(0, "a"; [tree!(0, "b"), tree!(0, "d")]),
            tree!(0, "a"; [tree!(0, "b"), tree!(0, "c"), tree!(0, "d")]),
        ),
        |stores, dst| vec![make_insert::<Tree, P>(at(stores, dst, &[1]), (NO, &[0, 1]))],
    );
}

#[test]
fn insert_first_and_last() {
    check(
        (
            tree!(0, "a"; [tree!(0, "b")]),
            tree!(0, "a"; [tree!(0, "x"), tree!(0, "b"), tree!(0, "y")]),
        ),
        |stores, dst| {
            vec![
                make_insert::<Tree, P>(at(stores, dst, &[0]), (NO, &[0, 0])),
                make_insert::<Tree, P>(at(stores, dst, &[2]), (NO, &[0, 2])),
            ]
        },
    );
}

/// An inserted node is created without children, they are inserted by the following actions.
#[test]
fn insert_subtree_top_down() {
    check(
        (
            tree!(0, "a"; [tree!(0, "b")]),
            tree!(0, "a"; [tree!(0, "b"), tree!(0, "c"; [tree!(0, "e"; [tree!(0, "f")]), tree!(0, "g")])]),
        ),
        |stores, dst| {
            vec![
                make_insert::<Tree, P>(at(stores, dst, &[1]), (NO, &[0, 1])),
                make_insert::<Tree, P>(at(stores, dst, &[1, 0]), (NO, &[0, 1, 0])),
                make_insert::<Tree, P>(at(stores, dst, &[1, 0, 0]), (NO, &[0, 1, 0, 0])),
                make_insert::<Tree, P>(at(stores, dst, &[1, 1]), (NO, &[0, 1, 1])),
            ]
        },
    );
}

#[test]
fn delete_subtree() {
    check(
        (
            tree!(0, "a"; [
                tree!(0, "b"; [
                    tree!(0, "c"),
                    tree!(0, "d"),
                ]),
                tree!(0, "e"),
            ]),
            tree!(0, "a"; [tree!(0, "e")]),
        ),
        |_, _| vec![make_delete::<Tree, P>((NO, &[0, 0]))],
    );
}

#[test]
fn delete_nested_leaf_then_sibling() {
    check(
        (
            tree!(0, "a"; [
                tree!(0, "b"; [
                    tree!(0, "c"),
                    tree!(0, "d"),
                ]),
                tree!(0, "e"),
            ]),
            tree!(0, "a"; [
                tree!(0, "b"; [
                    tree!(0, "c"),
                ]),
            ]),
        ),
        |_, _| {
            vec![
                make_delete::<Tree, P>((NO, &[0, 0, 1])),
                // `e` is at offset 1 of the root
                make_delete::<Tree, P>((NO, &[0, 1])),
            ]
        },
    );
}

#[test]
fn update_root_and_nested() {
    check(
        (
            tree!(0, "a"; [
                tree!(0, "b"; [
                    tree!(0, "c")])]),
            tree!(0, "z"; [
                tree!(0, "b"; [
                    tree!(0, "y"),
                ]),
            ]),
        ),
        |stores, _| {
            vec![
                make_update::<Tree, P>(label(stores, "z"), (NO, &[0]), (NO, &[0])),
                make_update::<Tree, P>(label(stores, "y"), (NO, &[0, 0, 0]), (NO, &[0, 0, 0])),
            ]
        },
    );
}

/// type and children are kept by an update
#[test]
fn update_keeps_children() {
    check(
        (
            tree!(0, "a"; [
                tree!(1, "b"; [
                    tree!(0, "c"),
                    tree!(0, "d"),
                ]),
            ]),
            tree!(0, "a"; [
                tree!(1, "x"; [
                    tree!(0, "c"),
                    tree!(0, "d"),
                ]),
            ]),
        ),
        |stores, _| {
            vec![make_update::<Tree, P>(
                label(stores, "x"),
                (NO, &[0, 0]),
                (NO, &[0, 0]),
            )]
        },
    );
}

#[test]
fn move_reorder_siblings() {
    check(
        (
            tree!(0, "a"; [
                tree!(0, "b"),
                tree!(0, "c"),
                tree!(0, "d"),
            ]),
            tree!(0, "a"; [
                tree!(0, "c"),
                tree!(0, "d"),
                tree!(0, "b"),
            ]),
        ),
        // the destination is relative to the tree without the moved node: a[c, d]
        |_, _| vec![make_move::<Tree, P>((NO, &[0, 0]), (NO, &[0, 2]))],
    );
    check(
        (
            tree!(0, "a"; [
                tree!(0, "b"),
                tree!(0, "c"),
                tree!(0, "d"),
            ]),
            tree!(0, "a"; [
                tree!(0, "d"),
                tree!(0, "b"),
                tree!(0, "c"),
            ]),
        ),
        |_, _| vec![make_move::<Tree, P>((NO, &[0, 2]), (NO, &[0, 0]))],
    );
}

#[test]
fn move_down_and_up() {
    let down = tree!(0, "a"; [
        tree!(0, "b"; [
            tree!(0, "c")]),
        tree!(0, "d")]);
    let up = tree!(0, "a"; [
        tree!(0, "b"),
        tree!(0, "d"; [
            tree!(0, "c")])]);
    let (down2, up2) = (
        tree!(0, "a"; [
            tree!(0, "b"; [
                tree!(0, "c")]),
            tree!(0, "d")]),
        tree!(0, "a"; [
            tree!(0, "b"),
            tree!(0, "d"; [
                tree!(0, "c")]),
        ]),
    );
    check((down, up), |_, _| {
        vec![make_move::<Tree, P>((NO, &[0, 0, 0]), (NO, &[0, 1, 0]))]
    });
    // and back
    check((up2, down2), |_, _| {
        vec![make_move::<Tree, P>((NO, &[0, 1, 0]), (NO, &[0, 0, 0]))]
    });
}

/// moving a node moves its subtree with it
#[test]
fn move_subtree() {
    check(
        (
            tree!(0, "a"; [
                tree!(0, "b"; [
                    tree!(0, "c"; [
                        tree!(0, "e")]),
                ]),
                tree!(0, "d")]),
            tree!(0, "a"; [
                tree!(0, "b"),
                tree!(0, "d"; [
                    tree!(0, "c"; [
                        tree!(0, "e")]),
                ]),
            ]),
        ),
        |_, _| vec![make_move::<Tree, P>((NO, &[0, 0, 0]), (NO, &[0, 1, 0]))],
    );
}

#[test]
fn move_and_update() {
    check(
        (
            tree!(0, "a"; [
                tree!(0, "b"; [
                    tree!(0, "c"; [
                        tree!(0, "e")]),]),
                tree!(0, "d")]),
            tree!(0, "a"; [
                tree!(0, "b"),
                tree!(0, "d"; [
                    tree!(0, "C"; [
                        tree!(0, "e")
                    ]),
                ]),
            ]),
        ),
        |stores, _| {
            vec![make_move_update::<Tree, P>(
                (NO, &[0, 0, 0]),
                label(stores, "C"),
                (NO, &[0, 1, 0]),
            )]
        },
    );
    // same but as an update then a move, how the generator emits it
    check(
        (
            tree!(0, "a"; [
                tree!(0, "b"; [
                    tree!(0, "c"; [
                        tree!(0, "e")])]),
                tree!(0, "d")]),
            tree!(0, "a"; [
                tree!(0, "b"),
                tree!(0, "d"; [
                    tree!(0, "C"; [
                        tree!(0, "e")
                    ])
                ])
            ]),
        ),
        |stores, _| {
            vec![
                make_update::<Tree, P>(label(stores, "C"), (NO, &[0, 0, 0]), (NO, &[0, 1, 0])),
                make_move::<Tree, P>((NO, &[0, 0, 0]), (NO, &[0, 1, 0])),
            ]
        },
    );
}

/// A new root is added after the previous one, the previous root is moved under it.
/// The previous root stays in `roots`.
#[test]
fn new_root_and_move_old_root() {
    let (mut stores, src, dst) = vpair_to_stores((
        tree!(0, "a"; [
            tree!(0, "b")]),
        tree!(0, "z"; [
            tree!(0, "a"; [
                tree!(0, "b")
            ])
        ]),
    ));
    let actions = vec![
        make_insert::<Tree, P>(dst, (NO, &[1])),
        make_move::<Tree, P>((NO, &[0]), (NO, &[1, 0])),
    ];
    let roots = apply(&mut stores, vec![src], actions);
    assert_eq!(roots.len(), 2);
    assert_eq!(roots[0], src, "the old root is untouched");
    assert_same_tree(&stores, roots[1], dst);
}

/// previous versions of the tree are left untouched in the store
#[test]
fn previous_versions_are_kept() {
    let (mut stores, src, dst) = vpair_to_stores((
        tree!(0, "a"; [
            tree!(0, "b"; [
                tree!(0, "c")]),
            tree!(0, "d")]),
        tree!(0, "a"; [
            tree!(0, "b"),
            tree!(0, "d")
        ]),
    ));
    let before = show(&stores, src);
    let roots = apply(
        &mut stores,
        vec![src],
        vec![make_delete::<Tree, P>((NO, &[0, 0, 0]))],
    );
    assert_same_tree(&stores, roots[0], dst);
    assert_ne!(roots[0], src);
    assert_eq!(show(&stores, src), before);
}

/// nodes that are not on the path of an action are shared, not copied
#[test]
fn unchanged_subtrees_are_shared() {
    let (mut stores, src, _) = vpair_to_stores((
        tree!(0, "a"; [
            tree!(0, "b"; [
                tree!(0, "c")]),
            tree!(0, "d"; [
                tree!(0, "e")
            ])
        ]),
        tree!(0, "a"),
    ));
    let roots = apply(
        &mut stores,
        vec![src],
        vec![make_delete::<Tree, P>((NO, &[0, 1, 0]))],
    );
    assert_eq!(at(&stores, roots[0], &[0]), at(&stores, src, &[0]));
    assert_ne!(at(&stores, roots[0], &[1]), at(&stores, src, &[1]));
}

#[test]
fn nothing_to_apply() {
    let (mut stores, src, _) = vpair_to_stores((tree!(0, "a"; [tree!(0, "b")]), tree!(0, "a")));
    assert_eq!(apply(&mut stores, vec![src], vec![]), vec![src]);
}

#[test]
#[should_panic(expected = "no child to remove")]
fn delete_missing_child() {
    let (mut stores, src, _) = vpair_to_stores((tree!(0, "a"; [tree!(0, "b")]), tree!(0, "a")));
    apply(
        &mut stores,
        vec![src],
        vec![make_delete::<Tree, P>((NO, &[0, 1]))],
    );
}

#[test]
fn delete_root_keeps_the_slot() {
    let (mut stores, src, _) = vpair_to_stores((tree!(0, "a"; [tree!(0, "b")]), tree!(0, "a")));
    let actions = vec![make_delete::<Tree, P>((NO, &[0]))];
    assert_eq!(apply(&mut stores, vec![src], actions), vec![src]);
}

#[test]
#[should_panic(expected = "cannot insert at offset")]
fn insert_too_far() {
    let (mut stores, src, dst) = vpair_to_stores((
        tree!(0, "a"; [tree!(0, "b")]),
        tree!(0, "a"; [tree!(0, "b"), tree!(0, "c")]),
    ));
    let sub = at(&stores, dst, &[1]);
    apply(
        &mut stores,
        vec![src],
        vec![make_insert::<Tree, P>(sub, (NO, &[0, 2]))],
    );
}

#[test]
#[should_panic(expected = "no child at offset")]
fn path_through_missing_node() {
    let (mut stores, src, _) = vpair_to_stores((tree!(0, "a"; [tree!(0, "b")]), tree!(0, "a")));
    apply(
        &mut stores,
        vec![src],
        vec![make_delete::<Tree, P>((NO, &[0, 3, 0]))],
    );
}

#[test]
#[should_panic(expected = "can only add a root after the last one")]
fn new_root_at_wrong_index() {
    let (mut stores, src, dst) = vpair_to_stores((tree!(0, "a"), tree!(0, "z")));
    apply(
        &mut stores,
        vec![src],
        vec![make_insert::<Tree, P>(dst, (NO, &[5]))],
    );
}

// # With the actions of the generator

type IdD = u16;
type Mpr<'a, HAST> = SimpleBfsMapper<
    'a,
    IdD,
    Decompressible<HAST, CompletePostOrder<u16, IdD>>,
    &'a Decompressible<HAST, CompletePostOrder<u16, IdD>>,
>;

/// compute the actions from `mappings` (pairs of paths) then apply them
#[track_caller]
fn generate_and_apply(pair: (ST, ST), mappings: &[(&[u8], &[u8])]) -> usize {
    let (mut stores, src, dst) = vpair_to_stores(pair);
    let src_arena = Decompressible::<_, CompletePostOrder<_, IdD>>::decompress(&stores, &src);
    let dst_arena = Decompressible::<_, CompletePostOrder<_, IdD>>::decompress(&stores, &dst);
    let mut ms = DefaultMappingStore::default();
    ms.topit(src_arena.len(), dst_arena.len());
    let (src_root, dst_root) = (src_arena.root(), dst_arena.root());
    for (s, d) in mappings {
        ms.link(src_arena.child(&src_root, s), dst_arena.child(&dst_root, d));
    }
    let dst_arena: Mpr<_> = SimpleBfsMapper::make(&dst_arena);
    let actions: ActionsVec<Action> =
        ScriptGenerator::_compute_actions(&stores, &src_arena, &dst_arena, &ms).unwrap();
    log::debug!("{:?}", actions);
    let n = actions.len();
    let mut roots = vec![src];
    apply_actions::<Tree, NS<Tree>, _>(actions, &mut roots, &mut stores.node_store);
    assert_same_tree(&stores, *roots.last().unwrap(), dst);
    n
}

#[test]
fn generated_example_action() {
    generate_and_apply(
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
    );
}

#[test]
fn generated_example_action2() {
    generate_and_apply(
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
    );
}

#[test]
fn generated_identical_trees() {
    let t = || tree!(0, "a"; [tree!(0, "b"), tree!(0, "c")]);
    let n = generate_and_apply((t(), t()), &[(&[], &[]), (&[0], &[0]), (&[1], &[1])]);
    assert_eq!(n, 0);
}

#[test]
fn generated_reorder() {
    generate_and_apply(
        (
            tree!(0, "a"; [tree!(0, "b"), tree!(0, "c"), tree!(0, "d")]),
            tree!(0, "a"; [tree!(0, "d"), tree!(0, "b"), tree!(0, "c")]),
        ),
        &[(&[], &[]), (&[0], &[1]), (&[1], &[2]), (&[2], &[0])],
    );
}

#[test]
fn generated_moved_and_renamed() {
    generate_and_apply(
        (
            tree!(0, "a"; [tree!(0, "b"; [tree!(0, "c")]), tree!(0, "d")]),
            tree!(0, "a"; [tree!(0, "b"), tree!(0, "d"; [tree!(0, "C")])]),
        ),
        &[(&[], &[]), (&[0], &[0]), (&[1], &[1]), (&[0, 0], &[1, 0])],
    );
}

#[test]
fn generated_renamed_root_with_new_and_deleted_children() {
    generate_and_apply(
        (
            tree!(0, "a"; [tree!(0, "b"), tree!(0, "c"; [tree!(0, "e")]), tree!(0, "d")]),
            tree!(0, "z"; [tree!(0, "b"), tree!(0, "x"; [tree!(0, "y")]), tree!(0, "d")]),
        ),
        &[(&[], &[]), (&[0], &[0]), (&[2], &[2])],
    );
}

#[test]
fn generated_unmapped_root_is_replaced() {
    generate_and_apply(
        (
            tree!(0, "a"; [tree!(0, "b")]),
            tree!(0, "z"; [tree!(0, "b")]),
        ),
        &[(&[0], &[0])],
    );
}

/// The root of `dst` is mapped to an inner node of `src`:
/// the node becomes a new root of the middle tree, and the old root is deleted.
#[test]
fn generated_root_mapped_to_inner_node() {
    let n = generate_and_apply(
        (
            tree!(0, "a"; [
                tree!(1, "b"; [
                    tree!(2, "c")]),
                tree!(2, "d")]),
            tree!(1, "b"; [
                tree!(2, "c")]),
        ),
        &[(&[0], &[]), (&[0, 0], &[0])],
    );
    // move of b to a new root, then deletion of what remains of the old root (d, then a)
    assert_eq!(n, 3);
}

/// The root of `src` is mapped to a node that is not the root of `dst`.
#[test]
fn generated_root_mapped_under_a_new_root() {
    generate_and_apply(
        (
            tree!(0, "a"; [
                tree!(2, "d")]),
            tree!(1, "z"; [
                tree!(0, "a"; [
                    tree!(2, "d")])]),
        ),
        &[(&[], &[0]), (&[0], &[0, 0])],
    );
}

/// Roots are exchanged: each one is mapped to a node of the other tree.
#[test]
fn generated_roots_mapped_across() {
    generate_and_apply(
        (
            tree!(0, "a"; [
                tree!(0, "b"; [
                    tree!(1, "x")])]),
            tree!(0, "b"; [
                tree!(0, "a"; [
                    tree!(1, "x")])]),
        ),
        &[(&[], &[0]), (&[0], &[]), (&[0, 0], &[0, 0])],
    );
}

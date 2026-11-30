//! A collection of actions that only keeps the constraints on the order of application that
//! come from the structure of the tree.
//!
//! [`super::action_vec::ActionsVec`] holds a single valid order of application,
//! where the paths of an action are relative to the result of all the previous ones.
//! The order of the actions of an edit script is mostly arbitrary though,
//! the only constraints that matter are structural, e.g.,
//! the parent of an inserted node has to be inserted before it,
//! and all the nodes of a deleted subtree have to be deleted before it (or with it).
//!
//! [`ActionsTree`] is a forest of actions organized by the path of the node they apply on.
//! An action can only be applied once the actions of its ancestors in the forest are,
//! the actions that are not ancestors of each others can be applied in any order.
//!
//! In a list of sibling [`Node`]s, no node is on the path of another,
//! and the path of a node ([`SimpleAction::path`]'s `ori`) is relative to its parent node.
//! Thus the path of a node from the root is the concatenation of
//! the paths of the nodes from the root of the forest to it.
//!
//! WIP:
//! Maybe it can be integrated in the existing script generator or it needs major changes.
//! Maybe an other algorithm similar to the Chawathe that better fits my needs exists in the literature.

use std::fmt::{Debug, Display};

use hyperast::PrimInt;
use hyperast::position::position_accessors::SharedPath;
use num_traits::ToPrimitive;

use super::Actions;
use super::script_generator_paths::{Act, ApplicablePath, SimpleAction};
use crate::tree::tree_path::{CompressedTreePath, shared_ancestors};

/// Value of [`Node::composed_offset`] for the actions that are not a part of a composed action.
pub const NOT_COMPOSED: u32 = u32::MAX;

#[derive(Debug)]
pub struct ActionsTree<A> {
    /// The roots of the forest.
    pub atomics: Vec<Node<A>>,
    /// Actions that are decomposed in multiple atomic ones of the forest,
    /// i.e., moves are an insertion plus a deletion.
    /// Atomic actions refer to them with [`Node::composed_offset`].
    pub composed: Vec<A>,
} // TODO use NS ? or a decompressed tree ?

#[derive(Debug)]
pub struct Node<A> {
    /// The path of the action is relative to the one of the parent node.
    pub action: A,
    /// Actions that can only be applied after this one.
    pub children: Vec<Node<A>>,
    /// Index in [`ActionsTree::composed`] of the composed action this one is a part of,
    /// [`NOT_COMPOSED`] if there is none.
    pub composed_offset: u32,
}

impl<A> Node<A> {
    /// The number of actions in this node and its descendants.
    pub fn size(&self) -> usize {
        1 + self.children.iter().map(|x| x.size()).sum::<usize>()
    }

    /// The composed action this one is a part of, see [`ActionsTree::composed`].
    pub fn composed(&self) -> Option<usize> {
        (self.composed_offset != NOT_COMPOSED).then_some(self.composed_offset as usize)
    }
}

pub trait NodeSummary {
    fn pretty(&self) -> impl Display + '_;
}

impl<A> Actions for ActionsTree<A> {
    /// The number of atomic actions, whatever their depth in the forest.
    fn len(&self) -> usize {
        self.atomics.iter().map(|x| x.size()).sum()
    }
}

impl<A> ActionsTree<A>
where
    Node<A>: NodeSummary,
{
    pub fn inspect(&self) -> impl Debug + '_ {
        struct Summary<'a, A>(&'a ActionsTree<A>);
        fn g<A>(a: &Node<A>, f: &mut std::fmt::Formatter<'_>, d: usize) -> std::fmt::Result
        where
            Node<A>: NodeSummary,
        {
            writeln!(f, "{}{}", " ".repeat(d * 2), NodeSummary::pretty(a))?;
            if d < 9 {
                for a in &a.children {
                    g(a, f, d + 1)?;
                }
            }
            Ok(())
        }
        impl<A> Debug for Summary<'_, A>
        where
            Node<A>: NodeSummary,
        {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                writeln!(f, "Changes:")?;
                for a in &self.0.atomics {
                    g(a, f, 1)?;
                }
                Ok(())
            }
        }
        Summary(self)
    }
}

type Action<L, Idx, I> = SimpleAction<L, CompressedTreePath<Idx>, I>;

impl<L: Clone, Idx: PrimInt, I: Clone> ActionsTree<Action<L, Idx, I>> {
    #[allow(clippy::new_without_default)]
    pub fn new() -> Self {
        Self {
            atomics: Default::default(),
            composed: Default::default(),
        }
    }

    /// Merge the `action` in the forest according to its path in the original tree (`ori`).
    ///
    /// - [`Act::Delete`], [`Act::Update`] and [`Act::Insert`] are added as they are.
    /// - [`Act::Move`] and [`Act::MovUpd`] are decomposed in two atomic actions:
    ///   the action itself (that is applied at the destination, thus it should be seen as an insertion)
    ///   and a deletion where the node comes from.
    ///   They both refer to `action` in [`Self::composed`].
    ///
    /// Merging an action never changes the relative order of the actions already there.
    /// The structure of the forest does not depend on the order actions are merged in
    /// (up to the order of siblings), except for actions on the same path (see `merge_node`).
    pub fn merge_ori(&mut self, action: &Action<L, Idx, I>) {
        match &action.action {
            Act::Delete {} | Act::Update { .. } | Act::Insert { .. } => {
                self.merge_node(action.clone(), NOT_COMPOSED);
            }
            Act::Move { from } | Act::MovUpd { from, .. } => {
                let composed_offset = (self.composed.len())
                    .to_u32()
                    .expect("too many composed actions");
                self.merge_node(action.clone(), composed_offset);
                let delete = SimpleAction {
                    path: ApplicablePath {
                        ori: from.ori.clone(),
                        mid: from.mid.clone(),
                    },
                    action: Act::Delete {},
                };
                self.merge_node(delete, composed_offset);
                self.composed.push(action.clone());
            }
        }
    }

    /// Add a node for `action`, its `ori` path is the one from the root of the forest.
    ///
    /// The new node:
    /// - is a descendant of the node of an action on one of its ancestors, if there is one,
    /// - is the parent of all the nodes of actions on its descendants,
    /// - is merged with the node of an action on the same path, if they are similar
    ///   (see [`similar`]), the one that is already there is kept, or else
    ///   it becomes the parent of this node, with an empty path.
    fn merge_node(&mut self, action: Action<L, Idx, I>, composed_offset: u32) {
        let mut path: Vec<Idx> = action.path.ori.iter().collect();
        let mut siblings = &mut self.atomics;
        // go down to the nodes of the closest ancestors
        loop {
            let found = siblings.iter().enumerate().find_map(|(i, x)| {
                let other = x.action.path.ori.iter();
                match shared_ancestors(path.iter().copied(), other) {
                    SharedPath::Submatch(shared) => Some((i, Some(shared.len()))),
                    SharedPath::Exact(_) => Some((i, None)),
                    SharedPath::Remain(_) | SharedPath::Different(_) => None,
                }
            });
            match found {
                Some((i, Some(shared))) => {
                    path.drain(..shared);
                    siblings = &mut siblings[i].children;
                }
                Some((i, None)) => {
                    Self::merge_same_path(&mut siblings[i], action, composed_offset);
                    return;
                }
                None => break,
            }
        }
        // `siblings` have no ancestor of the action, but it can be an ancestor of some of them
        let descendants: Vec<usize> = (siblings.iter().enumerate())
            .filter(|(_, x)| {
                let other = x.action.path.ori.iter();
                matches!(
                    shared_ancestors(path.iter().copied(), other),
                    SharedPath::Remain(_)
                )
            })
            .map(|(i, _)| i)
            .collect();
        let at = descendants.first().copied().unwrap_or(siblings.len());
        let mut children = Vec::with_capacity(descendants.len());
        for i in descendants.into_iter().rev() {
            let mut x = siblings.remove(i);
            let relative: Vec<Idx> = x.action.path.ori.iter().skip(path.len()).collect();
            x.action.path.ori = relative.into();
            children.push(x);
        }
        children.reverse();
        let mut action = action;
        action.path.ori = path.into();
        siblings.insert(
            at,
            Node {
                action,
                children,
                composed_offset,
            },
        );
    }

    /// Both are on the same path.
    fn merge_same_path(
        node: &mut Node<Action<L, Idx, I>>,
        mut action: Action<L, Idx, I>,
        composed_offset: u32,
    ) {
        // TODO also compare content of action
        if similar(&action.action, &node.action.action) {
            // keeps the first composed action, the others are still in `ActionsTree::composed`
            node.composed_offset = node.composed_offset.min(composed_offset);
            return;
        }
        // the paths are relative to the parent of the node, they are the same
        action.path.ori = node.action.path.ori.clone();
        let new = Node {
            action,
            children: vec![],
            composed_offset,
        };
        let mut previous = std::mem::replace(node, new);
        previous.action.path.ori = Vec::<Idx>::new().into();
        node.children.push(previous);
    }
}

/// Two actions on the same path that are considered to be the same node of the forest.
fn similar<L, P, I>(a: &Act<L, P, I>, b: &Act<L, P, I>) -> bool {
    matches!(
        (a, b),
        (Act::Delete { .. }, Act::Delete { .. })
            | (Act::Delete { .. }, Act::Move { .. })
            | (Act::Move { .. }, Act::Delete { .. })
            | (Act::Update { .. }, Act::Update { .. })
            | (Act::Insert { .. }, Act::Insert { .. })
            | (Act::Insert { .. }, Act::Move { .. })
            | (Act::Move { .. }, Act::Insert { .. })
            | (Act::Move { .. }, Act::Move { .. })
            | (Act::MovUpd { .. }, Act::MovUpd { .. })
    )
}

#[cfg(test)]
mod tests {
    use rand::seq::SliceRandom;
    use rand::{Rng, SeedableRng};

    use super::*;
    use crate::actions::action_vec::ActionsVec;

    type A = SimpleAction<u16, CompressedTreePath<u16>, u32>;
    type T = ActionsTree<A>;

    fn path(p: &[u16]) -> CompressedTreePath<u16> {
        p.to_vec().into()
    }

    fn applicable(ori: &[u16]) -> ApplicablePath<CompressedTreePath<u16>> {
        ApplicablePath {
            ori: path(ori),
            mid: path(ori),
        }
    }

    fn delete(ori: &[u16]) -> A {
        SimpleAction {
            path: applicable(ori),
            action: Act::Delete {},
        }
    }

    fn insert(ori: &[u16]) -> A {
        SimpleAction {
            path: applicable(ori),
            action: Act::Insert { sub: 0 },
        }
    }

    fn update(ori: &[u16]) -> A {
        SimpleAction {
            path: applicable(ori),
            action: Act::Update {
                new: 1,
                before: applicable(ori),
            },
        }
    }

    fn mov(from: &[u16], to: &[u16]) -> A {
        SimpleAction {
            path: applicable(to),
            action: Act::Move {
                from: applicable(from),
            },
        }
    }

    fn mov_upd(from: &[u16], to: &[u16]) -> A {
        SimpleAction {
            path: applicable(to),
            action: Act::MovUpd {
                from: applicable(from),
                new: 1,
            },
        }
    }

    fn tree(actions: &[A]) -> T {
        let mut t = T::new();
        for a in actions {
            t.merge_ori(a);
        }
        t
    }

    /// Nodes with their path from the root, and the path of their parent
    #[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Clone)]
    struct Canon {
        path: Vec<u16>,
        relative: Vec<u16>,
        kind: char,
        children: Vec<Canon>,
    }

    fn kind(a: &A) -> char {
        match a.action {
            Act::Delete { .. } => 'd',
            Act::Update { .. } => 'u',
            Act::Move { .. } => 'm',
            Act::MovUpd { .. } => 'M',
            Act::Insert { .. } => 'i',
        }
    }

    /// siblings are sorted, their order is not significant
    fn canon(nodes: &[Node<A>], parent: &[u16]) -> Vec<Canon> {
        let mut r: Vec<_> = nodes
            .iter()
            .map(|n| {
                let relative: Vec<u16> = n.action.path.ori.iter().collect();
                let abs = [parent, &relative].concat();
                Canon {
                    children: canon(&n.children, &abs),
                    path: abs,
                    relative,
                    kind: kind(&n.action),
                }
            })
            .collect();
        r.sort();
        r
    }

    fn flatten(c: &[Canon], out: &mut Vec<(Vec<u16>, char)>) {
        for c in c {
            out.push((c.path.clone(), c.kind));
            flatten(&c.children, out);
        }
    }

    /// all (path from the root, kind) of the tree, sorted
    fn all(t: &T) -> Vec<(Vec<u16>, char)> {
        let mut r = vec![];
        flatten(&canon(&t.atomics, &[]), &mut r);
        r.sort();
        r
    }

    fn is_prefix(a: &[u16], b: &[u16]) -> bool {
        b.len() >= a.len() && &b[..a.len()] == a
    }

    /// No sibling is on the path of another one, and children are below their parent.
    #[track_caller]
    fn check_invariants(t: &T) {
        fn check(c: &[Canon]) {
            for (i, a) in c.iter().enumerate() {
                for b in &c[i + 1..] {
                    assert!(
                        !is_prefix(&a.path, &b.path) && !is_prefix(&b.path, &a.path),
                        "siblings {:?} and {:?} are on the same path",
                        a.path,
                        b.path
                    );
                }
                for x in &a.children {
                    assert!(is_prefix(&a.path, &x.path), "{:?} {:?}", a.path, x.path);
                }
                check(&a.children);
            }
        }
        check(&canon(&t.atomics, &[]));
    }

    #[test]
    fn empty() {
        let t = T::new();
        assert_eq!(t.len(), 0);
        assert!(t.is_empty());
        assert!(t.composed.is_empty());
    }

    #[test]
    fn unrelated_actions_are_siblings() {
        let t = tree(&[delete(&[1, 0]), delete(&[1, 1]), update(&[2]), insert(&[0])]);
        assert_eq!(t.atomics.len(), 4);
        assert!(t.atomics.iter().all(|x| x.children.is_empty()));
        assert_eq!(t.len(), 4);
        check_invariants(&t);
    }

    #[test]
    fn descendant_goes_below_ancestor_with_relative_path() {
        let t = tree(&[delete(&[0, 1]), delete(&[0, 1, 2, 3])]);
        assert_eq!(t.atomics.len(), 1);
        let parent = &t.atomics[0];
        assert_eq!(parent.action.path.ori, path(&[0, 1]));
        assert_eq!(parent.children.len(), 1);
        assert_eq!(parent.children[0].action.path.ori, path(&[2, 3]));
        assert_eq!(t.len(), 2);
    }

    #[test]
    fn ancestor_merged_after_its_descendant() {
        let t = tree(&[delete(&[0, 1, 2, 3]), delete(&[0, 1])]);
        assert_eq!(t.atomics.len(), 1);
        let parent = &t.atomics[0];
        assert_eq!(parent.action.path.ori, path(&[0, 1]));
        assert_eq!(parent.children.len(), 1);
        assert_eq!(parent.children[0].action.path.ori, path(&[2, 3]));
    }

    /// An ancestor adopts all the actions below it, not only the first.
    #[test]
    fn ancestor_adopts_all_its_descendants() {
        let t = tree(&[
            delete(&[1, 2]),
            delete(&[0]),
            delete(&[1, 3, 0]),
            delete(&[1, 4]),
            delete(&[1]),
        ]);
        check_invariants(&t);
        assert_eq!(t.atomics.len(), 2);
        let one = t
            .atomics
            .iter()
            .find(|x| x.action.path.ori == path(&[1]))
            .unwrap();
        let mut cs: Vec<Vec<u16>> = one
            .children
            .iter()
            .map(|x| x.action.path.ori.iter().collect())
            .collect();
        cs.sort();
        assert_eq!(cs, vec![vec![2], vec![3, 0], vec![4]]);
    }

    /// The new node takes the place of the first node it adopts, order of the others is kept.
    #[test]
    fn siblings_order_is_kept() {
        let t = tree(&[
            delete(&[0]),
            delete(&[1, 0]),
            delete(&[2]),
            delete(&[1, 1]),
            delete(&[3]),
            delete(&[1]),
        ]);
        let ps: Vec<_> = t
            .atomics
            .iter()
            .map(|x| x.action.path.ori.iter().collect::<Vec<u16>>())
            .collect();
        assert_eq!(ps, vec![vec![0], vec![1], vec![2], vec![3]]);
        let cs: Vec<_> = t.atomics[1]
            .children
            .iter()
            .map(|x| x.action.path.ori.iter().collect::<Vec<u16>>())
            .collect();
        assert_eq!(cs, vec![vec![0], vec![1]]);
    }

    #[test]
    fn root_path_is_an_ancestor_of_everything() {
        let t = tree(&[delete(&[0, 1]), delete(&[2]), update(&[])]);
        check_invariants(&t);
        assert_eq!(t.atomics.len(), 1);
        assert_eq!(t.atomics[0].children.len(), 2);
        let t = tree(&[update(&[]), delete(&[0, 1]), delete(&[2])]);
        assert_eq!(t.atomics.len(), 1);
        assert_eq!(t.atomics[0].children.len(), 2);
    }

    #[test]
    fn same_actions_on_the_same_path_are_merged() {
        for (a, b) in [
            (delete(&[0, 1]), delete(&[0, 1])),
            (update(&[0, 1]), update(&[0, 1])),
            (insert(&[0, 1]), insert(&[0, 1])),
            (delete(&[0, 1]), mov(&[3], &[0, 1])),
            (insert(&[0, 1]), mov(&[3], &[0, 1])),
            (mov(&[3], &[0, 1]), mov(&[4], &[0, 1])),
            (mov_upd(&[3], &[0, 1]), mov_upd(&[4], &[0, 1])),
        ] {
            let t = tree(&[a, b]);
            // moves also delete from their source
            let at: Vec<_> = all(&t).into_iter().filter(|(p, _)| p == &[0, 1]).collect();
            assert_eq!(at.len(), 1, "{at:?}");
            check_invariants(&t);
        }
    }

    /// The previous action is kept
    #[test]
    fn merged_actions_keep_the_first_one() {
        let t = tree(&[delete(&[0, 1]), delete(&[0, 1, 2]), delete(&[0, 1])]);
        assert_eq!(t.len(), 2);
        let t = tree(&[update(&[0]), update(&[0])]);
        assert_eq!(t.len(), 1);
    }

    #[test]
    fn different_actions_on_the_same_path_are_nested() {
        let t = tree(&[update(&[0, 1]), delete(&[0, 1])]);
        check_invariants(&t);
        assert_eq!(t.atomics.len(), 1);
        // the last one is the parent
        let parent = &t.atomics[0];
        assert_eq!(kind(&parent.action), 'd');
        assert_eq!(parent.action.path.ori, path(&[0, 1]));
        assert_eq!(parent.children.len(), 1);
        let child = &parent.children[0];
        assert_eq!(kind(&child.action), 'u');
        assert_eq!(child.action.path.ori.iter().count(), 0);
        assert_eq!(t.len(), 2);
    }

    #[test]
    fn nested_same_path_keeps_the_descendants() {
        let t = tree(&[
            update(&[0, 1]),
            delete(&[0, 1, 2]),
            delete(&[0, 1]),
            insert(&[0, 1, 3]),
        ]);
        check_invariants(&t);
        assert_eq!(t.len(), 4);
        assert_eq!(
            all(&t),
            vec![
                (vec![0, 1], 'd'),
                (vec![0, 1], 'u'),
                (vec![0, 1, 2], 'd'),
                (vec![0, 1, 3], 'i'),
            ]
        );
    }

    #[test]
    fn move_is_an_action_on_the_destination_and_a_deletion_at_the_source() {
        let t = tree(&[mov(&[2, 1], &[0, 3])]);
        assert_eq!(t.composed.len(), 1);
        assert_eq!(t.len(), 2);
        assert_eq!(
            all(&t),
            vec![(vec![0, 3], 'm'), (vec![2, 1], 'd')],
            "{:?}",
            t
        );
        for n in &t.atomics {
            assert_eq!(n.composed_offset, 0);
            assert_eq!(n.composed(), Some(0));
        }
        assert_eq!(kind(&t.composed[0]), 'm');
        assert_eq!(t.composed[0].path.ori, path(&[0, 3]));
    }

    #[test]
    fn move_update_is_also_composed() {
        let t = tree(&[mov_upd(&[2, 1], &[0, 3])]);
        assert_eq!(t.composed.len(), 1);
        assert_eq!(all(&t), vec![(vec![0, 3], 'M'), (vec![2, 1], 'd')]);
        assert!(t.atomics.iter().all(|n| n.composed() == Some(0)));
    }

    #[test]
    fn each_composed_action_has_its_offset() {
        let t = tree(&[
            delete(&[5]),
            mov(&[2, 1], &[0, 3]),
            update(&[6]),
            mov_upd(&[7], &[1]),
        ]);
        assert_eq!(t.composed.len(), 2);
        let offsets = |p: &[u16]| -> Option<usize> {
            fn find(ns: &[Node<A>], p: &[u16], parent: &[u16]) -> Option<usize> {
                for n in ns {
                    let abs = [parent, &n.action.path.ori.iter().collect::<Vec<_>>()].concat();
                    if abs == p {
                        return n.composed();
                    }
                    if let Some(x) = find(&n.children, p, &abs) {
                        return Some(x);
                    }
                }
                None
            }
            find(&t.atomics, p, &[])
        };
        assert_eq!(offsets(&[5]), None);
        assert_eq!(offsets(&[6]), None);
        assert_eq!(offsets(&[0, 3]), Some(0));
        assert_eq!(offsets(&[2, 1]), Some(0));
        assert_eq!(offsets(&[1]), Some(1));
        assert_eq!(offsets(&[7]), Some(1));
    }

    #[test]
    fn composed_offset_of_a_merged_node_is_the_first_one() {
        // the second move deletes from where the first one deletes
        let t = tree(&[mov(&[2], &[0]), mov(&[2], &[1])]);
        assert_eq!(t.composed.len(), 2);
        let d = t
            .atomics
            .iter()
            .find(|n| kind(&n.action) == 'd')
            .expect("a deletion");
        assert_eq!(d.composed(), Some(0));
        assert_eq!(t.len(), 3);
    }

    #[test]
    fn a_move_nests_in_the_structure() {
        // moving a node and one of its descendants from the same subtree
        let t = tree(&[mov(&[2, 1, 0], &[0]), mov(&[2, 1], &[1]), delete(&[2])]);
        check_invariants(&t);
        assert_eq!(
            all(&t),
            vec![
                (vec![0], 'm'),
                (vec![1], 'm'),
                (vec![2], 'd'),
                (vec![2, 1], 'd'),
                (vec![2, 1, 0], 'd'),
            ]
        );
        let deletes = t.atomics.iter().find(|n| kind(&n.action) == 'd').unwrap();
        assert_eq!(deletes.action.path.ori, path(&[2]));
        assert_eq!(deletes.children[0].action.path.ori, path(&[1]));
        assert_eq!(deletes.children[0].children[0].action.path.ori, path(&[0]));
    }

    #[test]
    fn mid_path_is_kept() {
        let mut a = delete(&[0, 1, 2]);
        a.path.mid = path(&[9, 9]);
        let mut b = delete(&[0, 1]);
        b.path.mid = path(&[8]);
        let t = tree(&[a, b]);
        assert_eq!(t.atomics[0].action.path.mid, path(&[8]));
        assert_eq!(t.atomics[0].children[0].action.path.mid, path(&[9, 9]));
    }

    #[test]
    fn len_counts_all_the_nodes() {
        let t = tree(&[
            delete(&[0]),
            delete(&[0, 1]),
            delete(&[0, 1, 2]),
            delete(&[1]),
        ]);
        assert_eq!(t.atomics.len(), 2);
        assert_eq!(t.len(), 4);
        assert_eq!(t.atomics[0].size(), 3);
    }

    #[test]
    fn inspect_summarizes_the_changes() {
        let t = tree(&[
            delete(&[0]),
            delete(&[0, 1]),
            update(&[0, 2]),
            insert(&[1]),
            mov(&[3], &[2]),
        ]);
        let s = format!("{:?}", t.inspect());
        assert!(s.starts_with("Changes:"), "{s}");
        // for each root: the kind and the number of descendants of each kind
        assert!(s.contains("Delete"), "{s}");
        assert!(s.contains("d:2 u:1 m:0 M:0 i:0"), "{s}");
        assert!(s.contains("Insert"), "{s}");
        assert!(s.contains("Move"), "{s}");
    }

    /// The previous test of this module: all deletions of an edit script.
    #[test]
    fn deletions_of_a_script() {
        let mut actions = ActionsVec::<A>::default();
        actions.0.push(delete(&[0, 1, 2]));
        actions.0.push(delete(&[0, 1, 2, 3]));
        actions.0.push(delete(&[0, 1, 2, 3, 4]));
        actions.0.push(delete(&[0, 1, 2, 3, 5]));
        let mut t = ActionsTree::new();
        for a in &actions.0 {
            t.merge_ori(a);
        }
        check_invariants(&t);
        assert_eq!(t.len(), 4);
        assert_eq!(t.atomics.len(), 1);
        // the descendants of 0.1.2.3 are siblings, because they are not on the same path
        let d = &t.atomics[0].children[0];
        assert_eq!(d.action.path.ori, path(&[3]));
        assert_eq!(d.children.len(), 2);
        assert_eq!(d.children[0].action.path.ori, path(&[4]));
        assert_eq!(d.children[1].action.path.ori, path(&[5]));
    }

    /// The structure does not depend on the order actions are merged in:
    /// an action always comes after the ones on its ancestors,
    /// and siblings are not ordered.
    #[test]
    fn structure_does_not_depend_on_the_order() {
        let mut rng = rand::rngs::StdRng::seed_from_u64(0xAC71);
        for _ in 0..300 {
            // distinct paths, of mixed kinds
            let n = rng.random_range(1..9);
            let mut paths: Vec<Vec<u16>> = vec![];
            while paths.len() < n {
                let len = rng.random_range(0..4);
                let p: Vec<u16> = (0..len).map(|_| rng.random_range(0..3)).collect();
                if !paths.contains(&p) {
                    paths.push(p);
                }
            }
            let actions: Vec<A> = paths
                .iter()
                .enumerate()
                .map(|(i, p)| match i % 3 {
                    0 => delete(p),
                    1 => update(p),
                    _ => insert(p),
                })
                .collect();
            let expected = {
                let t = tree(&actions);
                check_invariants(&t);
                assert_eq!(t.len(), n);
                canon(&t.atomics, &[])
            };
            for _ in 0..10 {
                let mut shuffled = actions.clone();
                shuffled.shuffle(&mut rng);
                let t = tree(&shuffled);
                check_invariants(&t);
                assert_eq!(t.len(), n);
                assert_eq!(canon(&t.atomics, &[]), expected, "{shuffled:?}");
            }
            // the parent of each action is the one on its closest ancestor
            let c = canon(&tree(&actions).atomics, &[]);
            fn check_parents(c: &[Canon], parent: Option<&Canon>, all: &[Vec<u16>]) {
                for x in c {
                    let closest = all
                        .iter()
                        .filter(|p| p.len() < x.path.len() && is_prefix(p, &x.path))
                        .max_by_key(|p| p.len());
                    assert_eq!(closest, parent.map(|p| &p.path));
                    check_parents(&x.children, Some(x), all);
                }
            }
            check_parents(&c, None, &paths);
        }
    }

    /// Whatever the order, the actions are the same.
    #[test]
    fn no_action_is_lost() {
        let mut rng = rand::rngs::StdRng::seed_from_u64(7);
        for _ in 0..200 {
            let n = rng.random_range(1..12);
            let actions: Vec<A> = (0..n)
                .map(|_| {
                    let len = rng.random_range(0..4);
                    let p: Vec<u16> = (0..len).map(|_| rng.random_range(0..3)).collect();
                    match rng.random_range(0..3) {
                        0 => delete(&p),
                        1 => update(&p),
                        _ => insert(&p),
                    }
                })
                .collect();
            let t = tree(&actions);
            check_invariants(&t);
            let mut expected: Vec<_> = actions
                .iter()
                .map(|a| (a.path.ori.iter().collect::<Vec<u16>>(), kind(a)))
                .collect();
            expected.sort();
            expected.dedup(); // same kind on the same path are merged
            let mut got = all(&t);
            got.dedup();
            assert_eq!(got, expected);
        }
    }

    // # with the actions of the generator

    use crate::decompressed_tree_store::bfs_wrapper::SimpleBfsMapper;
    use crate::decompressed_tree_store::{CompletePostOrder, ShallowDecompressedTreeStore};
    use crate::mappings::{DefaultMappingStore, MappingStore};
    use crate::matchers::Decompressible;
    use crate::tests::examples::{example_action, example_action2};
    use hyperast::test_utils::simple_tree::vpair_to_stores;
    use hyperast::types::DecompressedFrom;

    type G = SimpleAction<u16, CompressedTreePath<u8>, u16>;

    type Mpr<'a, HAST> = SimpleBfsMapper<
        'a,
        u16,
        Decompressible<HAST, CompletePostOrder<u16, u16>>,
        &'a Decompressible<HAST, CompletePostOrder<u16, u16>>,
    >;

    fn generate(
        pair: (
            hyperast::test_utils::simple_tree::SimpleTree<u8>,
            hyperast::test_utils::simple_tree::SimpleTree<u8>,
        ),
        mappings: &[(&[u8], &[u8])],
    ) -> ActionsVec<G> {
        let (stores, src, dst) = vpair_to_stores(pair);
        let src_arena = Decompressible::<_, CompletePostOrder<_, u16>>::decompress(&stores, &src);
        let dst_arena = Decompressible::<_, CompletePostOrder<_, u16>>::decompress(&stores, &dst);
        let mut ms = DefaultMappingStore::default();
        ms.topit(src_arena.len(), dst_arena.len());
        let (src_root, dst_root) = (src_arena.root(), dst_arena.root());
        for (s, d) in mappings {
            ms.link(src_arena.child(&src_root, s), dst_arena.child(&dst_root, d));
        }
        let dst_arena: Mpr<_> = SimpleBfsMapper::make(&dst_arena);
        crate::actions::script_generator_paths::ScriptGenerator::_compute_actions(
            &stores, &src_arena, &dst_arena, &ms,
        )
        .unwrap()
    }

    /// Merge the actions of a script, in the order of the script or in the reverse one.
    fn merge_script(actions: &ActionsVec<G>, rev: bool) -> ActionsTree<G> {
        let mut t = ActionsTree::new();
        if rev {
            actions.0.iter().rev().for_each(|a| t.merge_ori(a));
        } else {
            actions.0.iter().for_each(|a| t.merge_ori(a));
        }
        t
    }

    #[test]
    fn merging_the_actions_of_generated_scripts() {
        let mappings: [&[(&[u8], &[u8])]; 2] = [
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
        ];
        for (pair, mappings) in [example_action(), example_action2()]
            .into_iter()
            .zip(mappings)
        {
            let actions = generate(pair, mappings);
            let moves = actions
                .0
                .iter()
                .filter(|a| matches!(a.action, Act::Move { .. } | Act::MovUpd { .. }))
                .count();
            assert!(moves > 0);
            let t = merge_script(&actions, false);
            let r = merge_script(&actions, true);
            for t in [&t, &r] {
                // each move is two atomic actions
                assert_eq!(t.composed.len(), moves);
                assert!(t.len() <= actions.len() + moves);
                // every composed action is referred by atomic ones
                let mut referred = vec![false; t.composed.len()];
                fn visit(ns: &[Node<G>], referred: &mut [bool]) {
                    for n in ns {
                        if let Some(c) = n.composed() {
                            referred[c] = true;
                        }
                        visit(&n.children, referred);
                    }
                }
                visit(&t.atomics, &mut referred);
                assert!(referred.iter().all(|x| *x), "{referred:?}");
                assert!(!format!("{:?}", t.inspect()).is_empty());
            }
        }
    }
}

//! Edit script generator, inspired by the implementation in gumtree (itself based on Chawathe et al.).
//!
//! Actions refer to nodes by id and position (like in gumtree): see [`SimpleAction`].
//! [`super::script_generator_paths`] implements the same algorithm with actions that are paths,
//! its documentation explains the algorithm (middle tree, letters `x`, `y`, `z`, `w`, `v` and `k`).
//! The tests of [`crate::tests::shared_generator_tests`] check that both do the same things.
//!
//! Differences with [`super::script_generator_paths`]:
//! - a node that is moved and renamed is a single [`SimpleAction::MoveUpdate`],
//! - every node that is deleted has its own [`SimpleAction::Delete`] (no subtree deletion),
//! - mappings are [`DefaultMappingStore`], and failures are panics.

use std::collections::BTreeSet;
use std::fmt::Debug;

use hyperast::types::{HyperAST, Labeled, NodeStore as _};
use num_traits::{PrimInt, ToPrimitive, cast};

use super::action_vec::ActionsVec;
use crate::decompressed_tree_store::{
    BreadthFirstIterable, DecompressedWithParent, FullyDecompressedTreeStore, PostOrder,
    PostOrderIterable,
};
use crate::mappings::{DefaultMappingStore, MappingStore, MonoMappingStore};
use crate::utils::sequence_algorithms::longest_common_subsequence;

/// `Src` identifies a node of the source tree (or of the middle tree),
/// `Dst` a node of the destination tree.
/// `parent` is the node of the destination under which the node is put, none for a root,
/// and `idx` the position among the children of the parent in the middle tree
/// (where the previous actions are applied).
#[derive(PartialEq, Eq)]
pub enum SimpleAction<Src, Dst, IdN, IdL, Idx> {
    Delete {
        tree: Src,
    },
    Update {
        src: Src,
        dst: Dst,
        old: IdL,
        new: IdL,
    },
    Move {
        sub: Src,
        parent: Option<Dst>,
        idx: Idx,
    },
    MoveUpdate {
        sub: Src,
        parent: Option<Dst>,
        idx: Idx,
        old: IdL,
        new: IdL,
    },
    Insert {
        sub: IdN,
        parent: Option<Dst>,
        idx: Idx,
    },
}

impl<Src: Debug, Dst: Debug, IdN: Debug, IdL, Idx: Debug> Debug
    for SimpleAction<Src, Dst, IdN, IdL, Idx>
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            SimpleAction::Delete { tree } => write!(f, "Del {:?}", tree),
            SimpleAction::Update { src, dst, .. } => write!(f, "Upd {:?} {:?}", src, dst),
            SimpleAction::Move { sub, parent, idx } => {
                write!(f, "Mov {:?} {:?} {:?}", sub, parent, idx)
            }
            SimpleAction::MoveUpdate {
                sub, parent, idx, ..
            } => write!(f, "MovUpd {:?} {:?} {:?}", sub, parent, idx),
            SimpleAction::Insert { sub, parent, idx } => {
                write!(f, "Ins {:?} {:?} {:?}", sub, parent, idx)
            }
        }
    }
}

/// Nodes that are "in order", i.e., already at their final position among their siblings.
struct InOrderNodes<IdD>(BTreeSet<IdD>);

/// A node of the middle tree.
struct MidNode<IdC, IdD> {
    /// The node itself for a root.
    parent: IdD,
    /// The node of the hyperAST this node currently stands for.
    compressed: IdC,
    children: Option<Vec<IdD>>,
}

#[allow(type_alias_bounds)]
type EditScript<HAST: HyperAST, IdD> =
    ActionsVec<SimpleAction<IdD, IdD, HAST::IdN, HAST::Label, HAST::Idx>>;

pub struct ScriptGenerator<'a, 'b, 'c, IdD: PrimInt + Debug, SS, SD, HAST: HyperAST + Copy> {
    store: HAST,
    /// The source tree, it is not modified, ids of the middle tree start with the ones of this tree.
    src_arena: &'a SS,
    /// The middle tree: the nodes of the source tree, then the inserted ones.
    mid_arena: Vec<MidNode<HAST::IdN, IdD>>,
    /// The roots of the middle tree, the first one is the root of the source tree.
    /// A new root is added when the root of the destination is not mapped to the root of the source,
    /// the previous ones are kept, as nodes that are not mapped are still to be deleted.
    mid_roots: Vec<IdD>,
    dst_arena: &'b SD,
    /// The mappings between the source and the destination.
    ori_mappings: Option<&'c DefaultMappingStore<IdD>>,
    /// The mappings between the middle tree and the destination,
    /// i.e., the original ones, and the ones of inserted nodes.
    cpy_mappings: DefaultMappingStore<IdD>,

    pub actions: EditScript<HAST, IdD>,

    src_in_order: InOrderNodes<IdD>,
    dst_in_order: InOrderNodes<IdD>,
}

impl<
    'a,
    'b,
    'c,
    IdD: PrimInt + Debug,
    SS: FullyDecompressedTreeStore<HAST, IdD>
        + DecompressedWithParent<HAST, IdD>
        + PostOrderIterable<HAST, IdD>
        + PostOrder<HAST, IdD>,
    SD: FullyDecompressedTreeStore<HAST, IdD>
        + DecompressedWithParent<HAST, IdD>
        + BreadthFirstIterable<HAST, IdD>,
    HAST: HyperAST + Copy,
> ScriptGenerator<'a, 'b, 'c, IdD, SS, SD, HAST>
where
    HAST::Label: Eq + Copy,
    HAST::IdN: Debug,
{
    pub fn compute_actions(
        store: HAST,
        src_arena: &'a SS,
        dst_arena: &'b SD,
        ms: &'c DefaultMappingStore<IdD>,
    ) -> EditScript<HAST, IdD> {
        Self::precompute_actions(store, src_arena, dst_arena, ms)
            .generate()
            .actions
    }

    pub fn precompute_actions(
        store: HAST,
        src_arena: &'a SS,
        dst_arena: &'b SD,
        ms: &'c DefaultMappingStore<IdD>,
    ) -> Self {
        Self::new(store, src_arena, dst_arena).init_cpy(ms)
    }

    fn new(store: HAST, src_arena: &'a SS, dst_arena: &'b SD) -> Self {
        Self {
            store,
            src_arena,
            mid_arena: vec![],
            mid_roots: vec![src_arena.root()],
            dst_arena,
            ori_mappings: None,
            cpy_mappings: Default::default(),
            actions: ActionsVec(vec![]),
            src_in_order: InOrderNodes(Default::default()),
            dst_in_order: InOrderNodes(Default::default()),
        }
    }

    /// Initialize the middle tree with a copy of the source tree, and its mappings with the given ones.
    fn init_cpy(mut self, ms: &'c DefaultMappingStore<IdD>) -> Self {
        self.ori_mappings = Some(ms);
        self.cpy_mappings = ms.clone();
        let root = self.src_arena.root();
        for x in self.src_arena.iter_df_post::<true>() {
            let children = self.src_arena.children(&x);
            let children = if !children.is_empty() {
                Some(children)
            } else {
                None
            };
            self.mid_arena.push(MidNode {
                parent: self.src_arena.parent(&x).unwrap_or(root),
                compressed: self.src_arena.original(&x),
                children,
            });
        }
        self
    }

    /// Generate the actions: insertions, moves and updates (top-down in the destination),
    /// then deletions (bottom-up in the middle tree).
    pub fn generate(mut self) -> Self {
        self.ins_mov_upd();
        self.del();
        self
    }

    fn ins_mov_upd(&mut self) {
        for x in self.dst_arena.iter_bf() {
            let y = self.dst_arena.parent(&x);
            let z = y.map(|y| self.cpy_mappings.get_src_unchecked(&y));
            let w = if !self.cpy_mappings.is_dst(&x) {
                self.insert_node(x, y, z)
            } else {
                self.map_node(x, y, z)
            };
            self.src_in_order.push(w);
            self.dst_in_order.push(x);
            self.align_children(&w, &x);
        }
    }

    /// `x` is not mapped: insert a new node in the middle tree for it, as a child of `z`.
    fn insert_node(&mut self, x: IdD, y: Option<IdD>, z: Option<IdD>) -> IdD {
        let k = self.pos_in_parent(&x, y);
        let w = self.make_inserted_node(&x);
        self.attach(z, w, k);
        self.actions.0.push(SimpleAction::Insert {
            sub: self.dst_arena.original(&x),
            parent: y, // different from original gt because in the general case parent might not exist in src
            idx: k,
        });
        w
    }

    /// `x` is mapped to a node `w` of the middle tree:
    /// move it under `z` if it is not already there, and update its label if it changes.
    fn map_node(&mut self, x: IdD, y: Option<IdD>, z: Option<IdD>) -> IdD {
        let w = self.cpy_mappings.get_src_unchecked(&x);
        let v = self.mid_arena[w.to_usize().unwrap()].parent;
        let v = if v == w { None } else { Some(v) };
        let w_l = self.label(&self.mid_arena[w.to_usize().unwrap()].compressed);
        let x_l = self.label(&self.dst_arena.original(&x));
        let renamed = w_l != x_l;
        let old_new = || {
            let msg = "no label, a given node type either always or never has a label";
            (w_l.expect(msg), x_l.expect(msg))
        };
        if z != v {
            // the position is the one among the siblings without `w`
            self.detach(w, v);
            let k = self.pos_in_parent(&x, y);
            let action = if renamed {
                let (old, new) = old_new();
                SimpleAction::MoveUpdate {
                    sub: w,
                    parent: y,
                    idx: k,
                    old,
                    new,
                }
            } else {
                SimpleAction::Move {
                    sub: w,
                    parent: y,
                    idx: k,
                }
            };
            if renamed {
                self.relabel(w, &x);
            }
            self.attach(z, w, k);
            self.actions.0.push(action);
        } else if renamed {
            let (old, new) = old_new();
            self.relabel(w, &x);
            self.actions.0.push(SimpleAction::Update {
                src: w,
                dst: x,
                old,
                new,
            });
        }
        w
    }

    fn label(&self, n: &HAST::IdN) -> Option<HAST::Label> {
        self.store
            .node_store()
            .scoped(n, |x| x.try_get_label().copied())
    }

    /// Deletions, of the nodes of the middle tree that are not mapped to a node of the destination.
    fn del(&mut self) {
        for root in self.mid_roots.clone() {
            // A root that was moved under another node is reached from its new root.
            if self.mid_arena[root.to_usize().unwrap()].parent != root {
                continue;
            }
            for w in Self::iter_mid_in_post_order(root, &self.mid_arena) {
                if !self.cpy_mappings.is_src(&w) {
                    self.actions.0.push(SimpleAction::Delete { tree: w });
                }
            }
        }
    }

    /// Make the children of `w` (in the middle tree) follow the order of the ones of `x` (in the destination),
    /// by moving the ones that are not part of the longest common subsequence.
    fn align_children(&mut self, w: &IdD, x: &IdD) {
        let w_c: &[IdD] = self.mid_arena[w.to_usize().unwrap()]
            .children
            .as_deref()
            .unwrap_or(&[]);
        self.src_in_order.remove_all(w_c);
        let x_c: Vec<IdD> = self.dst_arena.children(x);
        self.dst_in_order.remove_all(&x_c);

        let s1: Vec<IdD> = (w_c.iter())
            .filter(|c| self.cpy_mappings.is_src(c))
            .filter(|c| x_c.contains(&self.cpy_mappings.get_dst_unchecked(c)))
            .copied()
            .collect();
        let s2: Vec<IdD> = (x_c.iter())
            .filter(|c| self.cpy_mappings.is_dst(c))
            .filter(|c| w_c.contains(&self.cpy_mappings.get_src_unchecked(c)))
            .copied()
            .collect();

        let lcs = self.lcs(&s1, &s2);

        for m in &lcs {
            self.src_in_order.push(m.0);
            self.dst_in_order.push(m.1);
        }

        for a in &s1 {
            for b in &s2 {
                if self.ori_mappings.unwrap().has(a, b) && !lcs.contains(&(*a, *b)) {
                    // `a` is removed first, the position is the one among the siblings without it
                    self.detach(*a, Some(*w));
                    let k = self.find_pos(b, x);
                    self.attach(Some(*w), *a, k);
                    self.actions.0.push(SimpleAction::Move {
                        sub: *a,
                        parent: Some(*x),
                        idx: k,
                    });
                    self.src_in_order.push(*a);
                    self.dst_in_order.push(*b);
                }
            }
        }
    }

    /// Position of `x`, a child of `y`, in the children of the node of the middle tree mapped to `y`,
    /// the first one without parent.
    fn pos_in_parent(&self, x: &IdD, y: Option<IdD>) -> HAST::Idx {
        y.map_or_else(num_traits::zero, |y| self.find_pos(x, &y))
    }

    /// Position of `x`, a child of `parent`, in the children of the node of the middle tree mapped to `parent`.
    ///
    /// It is right after the closest previous sibling of `x` that is in order.
    fn find_pos(&self, x: &IdD, parent: &IdD) -> HAST::Idx {
        let siblings = self.dst_arena.children(parent);

        for c in &siblings {
            if self.dst_in_order.contains(c) {
                if c == x {
                    return num_traits::zero();
                } else {
                    break;
                }
            }
        }
        let xpos = self.dst_arena.position_in_parent(x).unwrap();
        let mut v: Option<IdD> = None;

        for c in siblings.iter().take(xpos) {
            if self.dst_in_order.contains(c) {
                v = Some(*c);
            };
        }

        let Some(v) = v else {
            return num_traits::zero();
        };

        let u = self.cpy_mappings.get_src_unchecked(&v);
        let upos: HAST::Idx = {
            let p = self.mid_arena[u.to_usize().unwrap()].parent;
            let r = self.mid_arena[p.to_usize().unwrap()]
                .children
                .as_ref()
                .unwrap()
                .iter()
                .position(|y| *y == u)
                .unwrap();
            cast::<usize, HAST::Idx>(r).unwrap()
        };
        upos + num_traits::one()
    }

    /// The longest common subsequence of the children of the middle tree and of the destination,
    /// where nodes are equal if they are mapped.
    fn lcs(&self, src_children: &[IdD], dst_children: &[IdD]) -> Vec<(IdD, IdD)> {
        longest_common_subsequence(src_children, dst_children, |src, dst| {
            self.cpy_mappings.has(src, dst)
        })
        .into_iter()
        .map(|m: (IdD, IdD)| {
            (
                src_children[m.0.to_usize().unwrap()],
                dst_children[m.1.to_usize().unwrap()],
            )
        })
        .collect()
    }

    /// Add a node to the middle tree for the node `x` of the destination, and map them.
    /// The node is not attached to a parent yet, see [`Self::attach`].
    fn make_inserted_node(&mut self, x: &IdD) -> IdD {
        let w = cast(self.mid_arena.len()).unwrap();
        self.mid_arena.push(MidNode {
            parent: w,
            compressed: self.dst_arena.original(x),
            children: None,
        });
        self.cpy_mappings.topit(
            self.cpy_mappings.src_to_dst.len(),
            self.cpy_mappings.dst_to_src.len(),
        );
        self.cpy_mappings.link(w, *x);
        w
    }

    /// Put `w` at the position `idx` of the children of `z` in the middle tree,
    /// or make it a new root if there is no `z`.
    fn attach(&mut self, z: Option<IdD>, w: IdD, idx: HAST::Idx) {
        let Some(z) = z else {
            self.mid_arena[w.to_usize().unwrap()].parent = w;
            self.mid_roots.push(w);
            return;
        };
        let zi = z.to_usize().unwrap();
        let idx = idx.to_usize().unwrap();
        if let Some(cs) = self.mid_arena[zi].children.as_mut() {
            cs.insert(idx, w)
        } else {
            self.mid_arena[zi].children = Some(vec![w])
        };
        self.mid_arena[w.to_usize().unwrap()].parent = z;
    }

    /// Remove `w` from the children of its parent `v` in the middle tree, the order of its siblings is kept.
    fn detach(&mut self, w: IdD, v: Option<IdD>) {
        let Some(v) = v else {
            return;
        };
        let cs = self.mid_arena[v.to_usize().unwrap()]
            .children
            .as_mut()
            .unwrap();
        let idx = cs.iter().position(|x| x == &w).unwrap();
        cs.remove(idx);
    }

    /// `w` stands for the node `x` of the destination from now on.
    fn relabel(&mut self, w: IdD, x: &IdD) {
        self.mid_arena[w.to_usize().unwrap()].compressed = self.dst_arena.original(x);
    }

    fn iter_mid_in_post_order(
        root: IdD,
        mid_arena: &[MidNode<HAST::IdN, IdD>],
    ) -> Iter<'_, HAST::IdN, IdD> {
        let parent: Vec<(IdD, usize)> = vec![(root, 0)];
        Iter { parent, mid_arena }
    }
}

/// Post-order iterator on the middle tree.
struct Iter<'a, IdC, IdD: PrimInt> {
    parent: Vec<(IdD, usize)>,
    mid_arena: &'a [MidNode<IdC, IdD>],
}

impl<IdC, IdD: PrimInt> Iterator for Iter<'_, IdC, IdD> {
    type Item = IdD;

    fn next(&mut self) -> Option<Self::Item> {
        loop {
            let (id, idx) = self.parent.pop()?;
            let curr = &self.mid_arena[id.to_usize().unwrap()];
            let Some(cs) = &curr.children else {
                return Some(id);
            };
            if cs.len() == idx {
                return Some(id);
            }
            self.parent.push((id, idx + 1));
            self.parent.push((cs[idx], 0));
        }
    }
}

impl<IdD: Ord> InOrderNodes<IdD> {
    fn remove_all(&mut self, w: &[IdD]) {
        for x in w {
            self.0.remove(x);
        }
    }

    fn push(&mut self, x: IdD) {
        self.0.insert(x);
    }

    fn contains(&self, x: &IdD) -> bool {
        self.0.contains(x)
    }
}

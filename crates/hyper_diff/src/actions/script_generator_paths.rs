//! Edit script generator, inspired by the implementation in gumtree (itself based on Chawathe et al.).
//!
//! It works on a *middle tree*: a mutable copy of the source tree on which each action is
//! simulated right after being emitted. That is why the paths of an action are of two kinds:
//! - `ori`: the path in the source tree for nodes that come from it, or in the destination tree
//!   for the ones that are inserted or moved to their place (see [`Act`]).
//! - `mid`: the path in the middle tree at the moment the action is applied,
//!   i.e., the paths are relative to the result of all the previous actions.
//!   The first element is the slot of a root of the middle tree (there can be more than one,
//!   when the root of the destination is not the root of the source).
//!
//! In the algorithm, the letters designate:
//! - `x`: a node of the destination, visited top-down, `y` its parent,
//! - `w`: the node of the middle tree mapped to `x` (or inserted for it), `z` the one mapped to `y`,
//! - `v`: the current parent of `w` in the middle tree, `k` the position of `x` in `z`.
//!
//! One step, when `x` is mapped to a node `w` that is not (yet) a child of `z`:
//!
//! ```text
//!    destination             middle tree, before        middle tree, after
//!
//!        y                        z   (mapped to y)          z
//!       /|\                      / \                        /|\
//!      a x b                    a'  b'                     a' w b'     w is the k-th child of z
//!        :
//!        : mapped to w           v                          v
//!        :                      /|\                        / \
//!        :                     c w d                      c   d
//!
//!                         => Move { from: path of w, to: path of z + [k] }
//! ```
//!
//! What is done for each `x`, and in which order (`x ~ w` means `x` is mapped to `w`):
//!
//! ```text
//!  generate()
//!   |
//!   |-- ins_mov_upd      x in destination, breadth-first (so `z` is already in place)
//!   |     |
//!   |     |-- x is not mapped              insert_node    Insert
//!   |     |-- x ~ w                        map_node
//!   |     |     |-- v != z                 move_node      [Update] then Move
//!   |     |     `-- v == z, labels differ  rename_node    Update
//!   |     `-- then, for every x             align_children Move the children of w
//!   |                                                      that are not in the LCS
//!   |                                                      with the ones of x
//!   |
//!   `-- del              post-order on the middle tree
//!                         Delete the nodes that are not mapped, a subtree that is entirely
//!                         deleted is deleted once, from its top
//! ```
//!
//! Each action is applied on the middle tree as soon as it is emitted:
//!
//! ```text
//!  middle tree           roots (slots)         `mid` path of a node
//!
//!   [0]    [1]           mid_root = [r0, r1]   [slot, child offset, child offset, ...]
//!    r0     r1
//!   / \      \           r1 only exists if the root of the destination
//!  .   .      .          is not mapped to r0 (new root, or an inner node that was moved out)
//! ```
//!

use std::collections::HashSet;
use std::fmt::{Debug, Display};
use std::hash::Hash;

use hyperast::PrimInt;
use num_traits::cast;

use hyperast::types::{HyperAST, HyperASTShared, Labeled};

use super::Actions;
use super::action_vec::ActionsVec;

use crate::decompressed_tree_store::{
    BreadthFirstIterable, DecompressedWithParent, FullyDecompressedTreeStore, PostOrder,
    PostOrderIterable, ShallowDecompressedTreeStore,
};
use crate::mappings::MonoMappingStore;
use crate::matchers::Mapping;
use crate::tree::tree_path::TreePath;
use crate::utils::sequence_algorithms::longest_common_subsequence;

#[derive(Clone)]
pub struct ApplicablePath<P> {
    pub ori: P,
    pub mid: P,
}

impl<P: PartialEq> PartialEq for ApplicablePath<P> {
    fn eq(&self, other: &Self) -> bool {
        self.ori == other.ori && self.mid == other.mid
    }
}
impl<P: Eq> Eq for ApplicablePath<P> {}

impl<P: Debug> Debug for ApplicablePath<P> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ApplicablePath")
            .field("orig", &self.ori)
            .field("mid", &self.mid)
            .finish()
    }
}

#[derive(Clone)]
pub enum Act<L, P, I> {
    Delete {},
    Update { before: ApplicablePath<P>, new: L },
    Move { from: ApplicablePath<P> },
    MovUpd { from: ApplicablePath<P>, new: L },
    Insert { sub: I },
}

impl<L, Idx, I> Debug for Act<L, Idx, I> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Delete { .. } => f.write_str("Delete"),
            Self::Update { .. } => f.write_str("Update"),
            Self::Move { .. } => f.write_str("Move"),
            Self::MovUpd { .. } => f.write_str("MovUpd"),
            Self::Insert { .. } => f.write_str("Insert"),
        }
    }
}

impl<L: PartialEq, Idx: PartialEq, I: PartialEq> PartialEq for Act<L, Idx, I> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (
                Self::Update {
                    before: l_before,
                    new: l_new,
                },
                Self::Update {
                    before: r_before,
                    new: r_new,
                },
            ) => l_before == r_before && l_new == r_new,
            (Self::Move { from: l_from }, Self::Move { from: r_from }) => l_from == r_from,
            (
                Self::MovUpd {
                    from: l_from,
                    new: l_new,
                },
                Self::MovUpd {
                    from: r_from,
                    new: r_new,
                },
            ) => l_from == r_from && l_new == r_new,
            (Self::Insert { sub: l_sub }, Self::Insert { sub: r_sub }) => l_sub == r_sub,
            _ => core::mem::discriminant(self) == core::mem::discriminant(other),
        }
    }
}
impl<L: Eq, P: Eq, I: Eq> Eq for Act<L, P, I> {}

#[derive(Clone)]
pub struct SimpleAction<L, P, I> {
    pub path: ApplicablePath<P>,
    pub action: Act<L, P, I>,
}
impl<L: PartialEq, P: PartialEq, I: PartialEq> PartialEq for SimpleAction<L, P, I> {
    fn eq(&self, other: &Self) -> bool {
        self.path == other.path && self.action == other.action
    }
}
impl<L: Eq, P: Eq, I: Eq> Eq for SimpleAction<L, P, I> {}

impl<L: Debug, P: Debug, I: Debug> Debug for SimpleAction<L, P, I> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.action {
            Act::Delete {} => write!(f, "Del {:?}", self.path),
            Act::Update { new, before } => write!(f, "Upd {:?} {:?} {:?}", new, before, self.path),
            Act::Move { from } => write!(f, "Mov {:?} {:?}", from, self.path),
            Act::MovUpd { from, new } => write!(f, "MoU {:?} {:?} {:?}", from, new, self.path),
            Act::Insert { sub } => write!(f, "Ins {:?} {:?}", sub, self.path),
        }
    }
}

impl<L: Debug, P: Debug, I: Debug> super::action_tree::NodeSummary
    for super::action_tree::Node<SimpleAction<L, P, I>>
{
    fn pretty(&self) -> impl std::fmt::Display + '_ {
        struct D<'a, L: Debug, P: Debug, I: Debug>(
            &'a super::action_tree::Node<SimpleAction<L, P, I>>,
        );
        impl<L: Debug, P: Debug, I: Debug> Display for D<'_, L, P, I> {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                let t = aux(self.0);
                let a = match self.0.action.action {
                    Act::Delete {} => "Delete",
                    Act::Update { .. } => "Update",
                    Act::Move { .. } => "Move",
                    Act::MovUpd { .. } => "MovUpd",
                    Act::Insert { .. } => "Insert",
                };
                let ori = &self.0.action.path.ori;
                write!(
                    f,
                    "{} {:?} d:{} u:{} m:{} M:{} i:{}",
                    a, ori, t.0, t.1, t.2, t.3, t.4
                )
            }
        }
        struct T(usize, usize, usize, usize, usize);
        impl std::ops::Add for T {
            type Output = T;

            fn add(self, rhs: Self) -> Self::Output {
                T(
                    self.0 + rhs.0,
                    self.1 + rhs.1,
                    self.2 + rhs.2,
                    self.3 + rhs.3,
                    self.4 + rhs.4,
                )
            }
        }
        impl std::iter::Sum for T {
            fn sum<I: Iterator<Item = Self>>(iter: I) -> Self {
                iter.fold(T(0, 0, 0, 0, 0), std::ops::Add::add)
            }
        }
        fn aux<L: Debug, P: Debug, I: Debug>(
            s: &super::action_tree::Node<SimpleAction<L, P, I>>,
        ) -> T {
            let t = match &s.action.action {
                Act::Delete {} => T(1, 0, 0, 0, 0),
                Act::Update { .. } => T(0, 1, 0, 0, 0),
                Act::Move { .. } => T(0, 0, 1, 0, 0),
                Act::MovUpd { .. } => T(0, 0, 0, 1, 0),
                Act::Insert { .. } => T(0, 0, 0, 0, 1),
            };
            t + s.children.iter().map(|x| aux(x)).sum()
        }
        D(self)
    }
}

/// Nodes that are "in order", i.e., already at their final position among their siblings.
struct InOrderNodes<IdD>(HashSet<IdD>);

type EditScriptError = String;

/// A node of the middle tree.
struct MidNode<IdC, IdD> {
    /// The node itself for a root.
    parent: IdD,
    /// The node of the hyperAST this node currently stands for.
    compressed: IdC,
    children: Option<Vec<IdD>>,
    /// Index of the last action applied on this node.
    action: Option<usize>,
}

impl<IdC: Debug, IdD: Debug> Debug for MidNode<IdC, IdD> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("MidNode")
            .field("parent", &self.parent)
            .field("compressed", &self.compressed)
            .field("children", &self.children)
            .finish()
    }
}

pub struct ScriptGenerator<'src, 'dst, IdM, SS, SD, HAST, M, P>
where
    HAST: HyperASTShared,
    M: MonoMappingStore,
{
    pub store: HAST,
    /// The source tree, it is not modified, ids of the middle tree start with the ones of this tree.
    src_arena: &'src SS,
    /// The middle tree: the nodes of the source tree, then the inserted ones.
    mid_arena: Vec<MidNode<HAST::IdN, IdM>>,
    /// The roots of the middle tree, a root keeps its slot even when it is not a root anymore.
    mid_root: Vec<IdM>,
    dst_arena: &'dst SD,
    /// The mappings between the middle tree and the destination,
    /// i.e., the original ones, and the ones of inserted nodes.
    cpy_mappings: M,
    /// Nodes of the middle tree with a descendant that is not deleted with it, or that was moved.
    dirty: bitvec::vec::BitVec,
    pub actions: ActionsVec<SimpleAction<HAST::Label, P, HAST::IdN>>,

    src_in_order: InOrderNodes<M::Src>,
    dst_in_order: InOrderNodes<M::Dst>,
}

#[allow(type_alias_bounds)]
type EditScriptResult<HAST: HyperAST, P: TreePath<Item = HAST::Idx>> =
    Result<ActionsVec<SimpleAction<HAST::Label, P, HAST::IdN>>, String>;

impl<
    IdD: PrimInt + Debug + Hash + PartialEq + Eq,
    SS: FullyDecompressedTreeStore<HAST, IdD>
        + DecompressedWithParent<HAST, IdD>
        + PostOrder<HAST, IdD>
        + PostOrderIterable<HAST, IdD>
        + Debug,
    SD: FullyDecompressedTreeStore<HAST, IdD>
        + DecompressedWithParent<HAST, IdD>
        + BreadthFirstIterable<HAST, IdD>,
    HAST: HyperAST + Copy,
    M: MonoMappingStore<Src = IdD, Dst = IdD> + Default + Clone,
    P: TreePath<Item = HAST::Idx>,
> ScriptGenerator<'_, '_, IdD, SS, SD, HAST, M, P>
where
    HAST::Label: Debug + Eq + Copy,
    HAST::IdN: Debug + Clone,
    P: From<Vec<HAST::Idx>> + Debug,
{
    pub fn compute_actions(hast: HAST, mapping: &Mapping<SS, SD, M>) -> EditScriptResult<HAST, P> {
        ScriptGenerator::new(hast, &mapping.src_arena, &mapping.dst_arena)
            .init_cpy(&mapping.mappings)
            .generate()
            .map(|x| x.actions)
    }
}

impl<'src, 'dst, IdD, SS, SD, HAST, M, P> ScriptGenerator<'src, 'dst, IdD, SS, SD, HAST, M, P>
where
    HAST::Label: Debug + Eq + Copy,
    HAST::IdN: Debug,
    P: From<Vec<HAST::Idx>> + Debug,
    IdD: PrimInt + Debug + Hash + PartialEq + Eq,
    HAST: HyperAST + Copy,
    M: MonoMappingStore<Src = IdD, Dst = IdD> + Default + Clone,
    P: TreePath<Item = HAST::Idx>,
{
    pub fn new(store: HAST, src_arena: &'src SS, dst_arena: &'dst SD) -> Self {
        Self {
            store,
            src_arena,
            mid_arena: vec![],
            mid_root: vec![],
            dst_arena,
            cpy_mappings: Default::default(),
            dirty: Default::default(),
            actions: ActionsVec::new(),
            src_in_order: InOrderNodes(Default::default()),
            dst_in_order: InOrderNodes(Default::default()),
        }
    }
}
impl<
    IdD: PrimInt + Debug + Hash + PartialEq + Eq,
    SS: FullyDecompressedTreeStore<HAST, IdD>
        + DecompressedWithParent<HAST, IdD>
        + PostOrder<HAST, IdD>
        + PostOrderIterable<HAST, IdD>
        + Debug,
    SD: FullyDecompressedTreeStore<HAST, IdD>
        + DecompressedWithParent<HAST, IdD>
        + BreadthFirstIterable<HAST, IdD>,
    HAST: HyperAST + Copy,
    M: MonoMappingStore<Src = IdD, Dst = IdD> + Default + Clone,
    P: TreePath<Item = HAST::Idx>,
> ScriptGenerator<'_, '_, IdD, SS, SD, HAST, M, P>
where
    HAST::Label: Debug + Eq + Copy,
    HAST::IdN: Debug,
    P: From<Vec<HAST::Idx>> + Debug,
{
    /// Initialize the middle tree with a copy of the source tree, and its mappings with the given ones.
    pub fn init_cpy(mut self, ms: &M) -> Self {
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
                action: None,
            });
            self.dirty.push(false);
        }
        self.mid_root = vec![root];
        self
    }
}

impl<
    IdD: PrimInt + Debug + Hash + PartialEq + Eq,
    SS: FullyDecompressedTreeStore<HAST, IdD>
        + DecompressedWithParent<HAST, IdD>
        + PostOrder<HAST, IdD>
        + PostOrderIterable<HAST, IdD>
        + Debug,
    SD: FullyDecompressedTreeStore<HAST, IdD>
        + DecompressedWithParent<HAST, IdD>
        + BreadthFirstIterable<HAST, IdD>,
    HAST: HyperAST + Copy,
    M: MonoMappingStore<Src = IdD, Dst = IdD> + Default + Clone,
    P: TreePath<Item = HAST::Idx>,
> ScriptGenerator<'_, '_, IdD, SS, SD, HAST, M, P>
where
    HAST::Label: Debug + Eq + Copy,
    HAST::IdN: Debug,
    P: From<Vec<HAST::Idx>> + Debug,
{
    pub fn _compute_actions(
        store: HAST,
        src_arena: &SS,
        dst_arena: &SD,
        ms: &M,
    ) -> EditScriptResult<HAST, P> {
        ScriptGenerator::new(store, src_arena, dst_arena)
            .init_cpy(ms)
            .generate()
            .map(|x| x.actions)
    }

    pub fn precompute_actions<'a>(
        store: HAST,
        src_arena: &'a SS,
        dst_arena: &'a SD,
        ms: &'a M,
    ) -> ScriptGenerator<'a, 'a, IdD, SS, SD, HAST, M, P> {
        ScriptGenerator::new(store, src_arena, dst_arena).init_cpy(ms)
    }

    /// Generate the actions: insertions, moves and updates (top-down in the destination),
    /// then deletions (bottom-up in the middle tree).
    pub fn generate(mut self) -> Result<Self, String> {
        self.ins_mov_upd()?;
        self.del()?;
        Ok(self)
    }

    fn ins_mov_upd(&mut self) -> Result<(), EditScriptError> {
        self.auxiliary_ins_mov_upd(&|_, _| ())
    }

    /// Insertions, moves and updates, in a top-down traversal of the destination.
    ///
    /// `f` is called on each node of the destination that is mapped,
    /// with the node of the hyperAST the node of the middle tree stands for before the update,
    /// and the node of the destination.
    pub fn auxiliary_ins_mov_upd(
        &mut self,
        f: &impl Fn(&HAST::IdN, &HAST::IdN),
    ) -> Result<(), EditScriptError> {
        for x in self.dst_arena.iter_bf() {
            let y = self.dst_arena.parent(&x);
            let z = y.map(|y| self.cpy_mappings.get_src_unchecked(&y));
            let w = if !self.cpy_mappings.is_dst(&x) {
                self.insert_node(x, y, z)?
            } else {
                self.map_node(f, x, y, z)?
            };
            self.src_in_order.push(w);
            self.dst_in_order.push(x);
            self.align_children(&w, &x);
        }
        Ok(())
    }

    /// `x` is not mapped: insert a new node in the middle tree for it, as a child of `z`.
    fn insert_node(&mut self, x: IdD, y: Option<IdD>, z: Option<IdD>) -> Result<IdD, String> {
        let k = y.map(|y| self.find_pos(&x, &y));
        let w = self.make_inserted_node(&x, &z);
        let ori = self.path_dst(&self.dst_arena.root(), &x);
        let mid = self.mid_dest(z, k.unwrap_or_else(num_traits::zero));
        let action = Act::Insert {
            sub: self.dst_arena.original(&x),
        };
        let action = SimpleAction {
            path: ApplicablePath { ori, mid },
            action,
        };
        if let Some(z) = z {
            let k = k.unwrap().index();
            if let Some(cs) = self.mid_arena[z.index()].children.as_mut() {
                cs.insert(k, w);
            } else {
                self.mid_arena[z.index()].children = Some(vec![w])
            }
        } else {
            self.mid_root.push(w);
        }
        self.mid_arena[w.index()].action = Some(self.actions.len());
        self.actions.push(action);
        self.debug_check_path(w);
        Ok(w)
    }

    /// `x` is mapped to a node `w` of the middle tree: move it under `z` if it is not already there,
    /// and update its label if it changes.
    fn map_node(
        &mut self,
        f: &impl Fn(&HAST::IdN, &HAST::IdN),
        x: IdD,
        y: Option<IdD>,
        z: Option<IdD>,
    ) -> Result<IdD, String> {
        let w = self.cpy_mappings.get_src_unchecked(&x);
        let v = self.mid_arena[w.index()].parent;
        let v = if v == w { None } else { Some(v) };

        let w_t = &self.mid_arena[w.index()].compressed;
        let x_t = &self.dst_arena.original(&x);
        f(w_t, x_t);
        let w_l = self.store.resolve(w_t).try_get_label().cloned();
        let x_l = self.store.resolve(x_t).try_get_label().cloned();

        if z != v {
            self.move_node(x, y, z, w, v, (w_l != x_l).then_some(x_l))?;
        } else if w_l != x_l {
            self.rename_node(x, w, x_l)?;
        }
        Ok(w)
    }

    /// `w` is mapped to `x` but is not at the right place, move it under `z` (`v` is its current parent).
    ///
    /// `renamed` holds the new label when it is also changed,
    /// it is applied (by an update) before the move.
    fn move_node(
        &mut self,
        x: IdD,
        y: Option<IdD>,
        z: Option<IdD>,
        w: IdD,
        v: Option<IdD>,
        renamed: Option<Option<HAST::Label>>,
    ) -> Result<(), EditScriptError> {
        let from = ApplicablePath {
            ori: self.orig_src(w),
            mid: self.path(w),
        };
        // Initial position of `w`, used by the update emitted before the move,
        // (`self.path(w)` is not valid anymore once `w` is removed from its parent).
        let before = ApplicablePath {
            ori: self.orig_src(w),
            mid: self.path(w),
        };
        if let Some(z) = z {
            // `w` cannot be moved under itself or one of its descendants.
            let mut a = z;
            loop {
                if a == w {
                    return Err(format!(
                        "w cannot be moved under one of its descendants, but w={:?} z={:?} v={:?}",
                        w, z, v
                    ));
                }
                let p = self.mid_arena[a.index()].parent;
                if p == a {
                    break;
                }
                a = p;
            }
        }
        // remove `w` from its parent
        if let Some(v) = v {
            let cs = self.mid_arena[v.index()].children.as_mut().unwrap();
            let idx = cs.iter().position(|x| x == &w).unwrap();
            cs.remove(idx);
            self.dirty.set(v.index(), true);
        }
        if let Some(z) = z {
            self.debug_check_path(z);
        }

        let k = y.map_or_else(num_traits::zero, |y| self.find_pos(&x, &y));
        let mid = self.mid_dest(z, k);
        let ori = self.path_dst(&self.dst_arena.root(), &x);

        if let Some(new) = renamed {
            let new =
                new.expect("no label on x, a given node type either always or never has a label");
            let path = ApplicablePath {
                ori: self.path_dst(&self.dst_arena.root(), &x),
                mid: self.mid_dest(z, k),
            };
            let action = self.make_update(x, w, new, before, path)?;
            self.actions.push(action);
        }

        // insert `w` in its new parent
        if let Some(z) = z {
            if let Some(cs) = self.mid_arena[z.index()].children.as_mut() {
                cs.insert(k.index(), w)
            } else {
                self.mid_arena[z.index()].children = Some(vec![w])
            };
            self.mid_arena[w.index()].parent = z;
        } else {
            // `x` is the root of the destination but `w` was not a root:
            // it becomes a new root of the middle tree (`mid_dest` gave its slot).
            // The old root, if any, stays in `mid_root` to keep the slots stable.
            self.mid_arena[w.index()].parent = w;
            self.mid_root.push(w);
        }
        self.mid_arena[w.index()].action = Some(self.actions.len());
        self.debug_check_path(w);
        self.actions.push(SimpleAction {
            path: ApplicablePath { ori, mid },
            action: Act::Move { from },
        });
        Ok(())
    }

    /// `w` is mapped to `x` and at the right place, but its label changes.
    fn rename_node(
        &mut self,
        x: IdD,
        w: IdD,
        x_l: Option<HAST::Label>,
    ) -> Result<(), EditScriptError> {
        let before = ApplicablePath {
            ori: self.orig_src(w),
            mid: self.path(w),
        };
        let path = ApplicablePath {
            ori: self.path_dst(&self.dst_arena.root(), &x),
            mid: self.path(w),
        };
        let x_l = x_l.expect("no label on x, a given node type either always or never has a label");
        let action = self.make_update(x, w, x_l, before, path)?;
        self.actions.push(action);
        Ok(())
    }

    /// Build the update of `w` to the label `x_l` of `x`, and apply it on the middle tree.
    /// The action has to be pushed by the caller.
    fn make_update(
        &mut self,
        x: IdD,
        w: IdD,
        x_l: HAST::Label,
        before: ApplicablePath<P>,
        path: ApplicablePath<P>,
    ) -> Result<SimpleAction<HAST::Label, P, HAST::IdN>, EditScriptError> {
        let action = Act::Update { new: x_l, before };
        let action = SimpleAction { path, action };
        debug_assert!(self.cpy_mappings.is_src(&w));
        debug_assert!(self.cpy_mappings.is_dst(&x));
        self.mid_arena[w.index()].compressed = self.dst_arena.original(&x);
        self.mid_arena[w.index()].action = Some(self.actions.len());
        Ok(action)
    }

    /// Deletions, of the nodes of the middle tree that are not mapped to a node of the destination.
    ///
    /// The middle tree is traversed bottom-up, and the path of a deletion is the one in the middle
    /// tree where the previous deletions are applied.
    /// Only the topmost deletion of a subtree that is entirely deleted is emitted (its parent deletes the rest),
    /// it is deferred (see `Ele::w`) until it is known if some of the ancestors are also deleted.
    pub fn del(&mut self) -> Result<(), EditScriptError> {
        // Inserted roots (e.g. when the roots are not mapped) hold moved subtrees too,
        // the paths of the deletions only depend on the position of the root, which is stable.
        for root in self.mid_root.clone() {
            // A root that was moved under another node is reached from its new root.
            // It keeps its slot, as slots of the other roots do not change.
            if self.mid_arena[root.index()].parent != root {
                continue;
            }
            self.del_from(root)?;
        }
        Ok(())
    }

    fn del_from(&mut self, root: IdD) -> Result<(), EditScriptError> {
        let mut parent: Vec<Ele<IdD, usize, _>> = vec![Ele::new(root)];
        loop {
            // next node in post-order
            let next;
            let waiting;
            loop {
                let Some(ele) = parent.pop() else {
                    next = None;
                    waiting = vec![];
                    break;
                };
                let Some(cs) = &self.mid_arena[ele.id.index()].children else {
                    next = Some(ele.id);
                    waiting = ele.w;
                    break;
                };
                if cs.len() == ele.idx {
                    next = Some(ele.id);
                    waiting = ele.w;
                    break;
                }
                let child = cs[ele.idx];
                parent.push(ele.inc());
                parent.push(Ele::new(child));
            }
            let Some(w) = next else {
                break;
            };
            if !self.cpy_mappings.is_src(&w) {
                let action = self.make_delete(&mut parent, w)?;
                if self.dirty[w.index()] {
                    // Non uniform deletion, some descendants are not deleted with it (they moved).
                    // Deletions of whole subtrees are deferred in the list of their parent, but the
                    // paths of the following deletions (and of the deferred ones) take them into account
                    // (they are computed in the tree where the previous deletions are applied).
                    // So the deferred ones of the ancestors have to be emitted first, outermost first.
                    for e in parent.iter_mut() {
                        self.actions.extend(std::mem::take(&mut e.w));
                    }
                    self.actions.extend(waiting);
                    log::trace!("{:?}", action);
                    self.actions.push(action);
                    // transitively
                    let v = self.mid_arena[w.index()].parent;
                    self.dirty.set(v.index(), true);
                } else if let Some(i) = parent.len().checked_sub(1) {
                    // uniform, so wait in parent
                    parent[i].w.push(action);
                } else {
                    log::trace!("{:?}", action);
                    self.actions.push(action);
                }
            } else {
                // same as above, the deferred deletions of ancestors come first
                for e in parent.iter_mut() {
                    self.actions.extend(std::mem::take(&mut e.w));
                }
                self.actions.extend(waiting);
            }
        }
        Ok(())
    }

    /// Build the deletion of `w` and apply it on the middle tree.
    fn make_delete<A>(
        &mut self,
        parent: &mut [Ele<IdD, usize, A>],
        w: IdD,
    ) -> Result<SimpleAction<HAST::Label, P, HAST::IdN>, EditScriptError> {
        let path = ApplicablePath {
            ori: self.orig_src(w),
            mid: self.path(w),
        };
        let v = self.mid_arena[w.index()].parent;
        if v != w {
            let cs = self.mid_arena[v.index()].children.as_mut().unwrap();
            let idx = cs.iter().position(|x| x == &w).unwrap();
            cs.remove(idx);
            let Some(parent) = parent.last_mut() else {
                unreachable!("there should be at least the root")
            };
            assert!(parent.idx > 0);
            parent.idx -= 1;
        }
        self.mid_arena[v.index()].action = Some(self.actions.len());
        let action = Act::Delete {};
        let action = SimpleAction { path, action };
        Ok(action)
    }

    /// Make the children of `w` (in the middle tree) follow the order of the ones of `x` (in the destination),
    /// by moving the ones that are not part of the longest common subsequence.
    fn align_children(&mut self, w: &IdD, x: &IdD) {
        let w_c: &[IdD] = self.mid_arena[w.index()].children.as_deref().unwrap_or(&[]);
        self.src_in_order.remove_all(w_c);
        let x_c = self.dst_arena.children(x);
        self.dst_in_order.remove_all(x_c.as_slice());

        let s1 = w_c
            .iter()
            .filter(|c| self.cpy_mappings.is_src(c))
            .filter(|c| x_c.contains(&self.cpy_mappings.get_dst_unchecked(c)))
            .copied()
            .collect::<Vec<_>>();

        let s2 = x_c
            .iter()
            .filter(|c| self.cpy_mappings.is_dst(c))
            .filter(|c| w_c.contains(&self.cpy_mappings.get_src_unchecked(c)))
            .copied()
            .collect::<Vec<_>>();

        let lcs = self.lcs(&s1, &s2);

        for m in &lcs {
            self.src_in_order.push(m.0);
            self.dst_in_order.push(m.1);
        }

        let src_len = self.src_arena.len();
        let z = *w;
        for a in &s1 {
            // Inserted nodes (that are not in the source) are at their place, only the others can be moved.
            // For these, `cpy_mappings` has the same mappings as the original ones.
            if a.index() >= src_len {
                continue;
            }
            for b in &s2 {
                if self.cpy_mappings.has(a, b) && !lcs.contains(&(*a, *b)) {
                    self.align_children_aux(x, z, a, b);
                    self.src_in_order.push(*a);
                    self.dst_in_order.push(*b);
                }
            }
        }
    }

    /// Move `a`, a child of `z`, to the position of `b` (a child of `x`) among its siblings.
    fn align_children_aux(&mut self, x: &IdD, z: IdD, a: &IdD, b: &IdD) {
        let from = ApplicablePath {
            ori: self.orig_src(*a),
            mid: self.path(*a),
        };
        // remove `a` first, the position is the one in the siblings without it
        let cs = self.mid_arena[z.index()].children.as_mut().unwrap();
        let idx = cs.iter().position(|x| x == a).unwrap();
        cs.remove(idx);
        let k = self.find_pos(b, x);
        let path = ApplicablePath {
            ori: self.orig_src(z).extend(&[k]),
            // the destination is where `a` is inserted in `z` below, once removed
            mid: self.path(z).extend(&[k]),
        };
        let action = Act::Move { from };
        let action = SimpleAction { path, action };
        let cs = self.mid_arena[z.index()].children.as_mut().unwrap();
        cs.insert(k.index(), *a);
        self.mid_arena[a.index()].parent = z;
        self.mid_arena[a.index()].action = Some(self.actions.len());
        self.debug_check_path(*a);

        self.actions.push(action);
    }

    /// Path in the source tree of a node of the middle tree that comes from it.
    fn orig_src(&self, v: IdD) -> P {
        debug_assert!(
            v.index() < self.src_arena.len(),
            "inserted nodes are not in the source tree"
        );
        self.src_arena.path(&self.src_arena.root(), &v).into()
    }

    /// Path in the middle tree where a node of the destination is put, as the `k`th child of `z`.
    ///
    /// Without `z`, the node is a new root of the middle tree, it is added after the existing ones,
    /// i.e., `mid_root` has to be extended with it right after (this is a path of length one,
    /// the slot of the root among the roots of the middle tree).
    fn mid_dest(&self, z: Option<IdD>, k: HAST::Idx) -> P {
        if let Some(z) = z {
            self.path(z).extend(&[k])
        } else {
            vec![cast(self.mid_root.len()).unwrap()].into()
        }
    }
}

impl<IdD, SS, SD, HAST, M, P> ScriptGenerator<'_, '_, IdD, SS, SD, HAST, M, P>
where
    P: From<Vec<HAST::Idx>> + Debug,
    IdD: PrimInt + Hash,
    HAST: HyperAST + Copy,
    SS: ShallowDecompressedTreeStore<HAST, M::Src>,
    SD: ShallowDecompressedTreeStore<HAST, IdD, IdD = IdD>,
    SD: DecompressedWithParent<HAST, M::Dst>,
    M: MonoMappingStore<Src = IdD, Dst = IdD>,
{
    /// Position of `x`, a child of `y`, in the children of the node of the middle tree mapped to `y`.
    ///
    /// It is right after the closest previous sibling of `x` that is in order.
    fn find_pos(&self, x: &M::Dst, y: &M::Dst) -> HAST::Idx {
        let siblings = self.dst_arena.children(y);

        for c in &siblings {
            if self.dst_in_order.contains(c) {
                if c == x {
                    return num_traits::zero();
                } else {
                    break;
                }
            }
        }
        let xpos: usize = self.dst_arena.position_in_parent(x).unwrap();
        let mut v: Option<M::Dst> = None;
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
            let p = self.mid_arena[u.index()].parent;
            let cs = self.mid_arena[p.index()].children.as_ref().unwrap();
            let r = cs.iter().position(|y| y == &u).unwrap();
            cast(r).unwrap()
        };
        upos + num_traits::one()
    }

    /// The longest common subsequence of the children of the middle tree and of the destination,
    /// where nodes are equal if they are mapped.
    fn lcs(&self, src_children: &[M::Src], dst_children: &[M::Dst]) -> Vec<(M::Src, M::Dst)> {
        longest_common_subsequence(src_children, dst_children, |src, dst| {
            self.cpy_mappings.has(src, dst)
        })
        .into_iter()
        .map(|m: (M::Src, M::Dst)| (src_children[m.0.index()], dst_children[m.1.index()]))
        .collect()
    }

    /// Add a node to the middle tree, for the node `x` of the destination, and map them.
    fn make_inserted_node(&mut self, x: &M::Dst, z: &Option<M::Dst>) -> IdD {
        let w = cast(self.mid_arena.len()).unwrap();
        let z = if let Some(z) = z { *z } else { w };
        self.mid_arena.push(MidNode {
            parent: z,
            compressed: self.dst_arena.original(x),
            children: None,
            action: None,
        });
        self.dirty.push(false);
        let (src_to_dst_l, dst_to_src_l) = self.cpy_mappings.capacity();
        self.cpy_mappings.topit(src_to_dst_l, dst_to_src_l);
        self.cpy_mappings.link(w, *x);
        w
    }

    /// Path in the destination tree.
    fn path_dst(&self, root: &M::Dst, x: &M::Dst) -> P {
        let mut r = vec![];
        let mut x = *x;
        loop {
            let p = self.dst_arena.parent(&x);
            if let Some(p) = p {
                r.push(self.dst_arena.position_in_parent(&x).unwrap());
                x = p
            } else {
                assert_eq!(root, &x);
                break;
            }
        }
        r.reverse();
        r.into()
    }

    /// Path in the middle tree, starting with the slot of the root.
    fn path(&self, mut z: IdD) -> P {
        let mut r = vec![];
        loop {
            let p = self.mid_arena[z.index()].parent;
            if p == z {
                let i = self
                    .mid_root
                    .iter()
                    .position(|x| x == &z)
                    .expect("expect the position of z in children of mid_root");
                r.push(cast(i).unwrap());
                break;
            } else {
                let i = self.mid_arena[p.index()]
                    .children
                    .as_ref()
                    .expect(
                        "parent should have children, current node should actually be one of them",
                    )
                    .iter()
                    .position(|x| x == &z)
                    .expect("expect the position of z in children of p");
                r.push(cast(i).unwrap());
                z = p;
            }
        }
        r.reverse();
        r.into()
    }

    /// Checks (in debug builds) that `w` is correctly attached in the middle tree,
    /// i.e., that it is in the children of its parent, up to a root.
    fn debug_check_path(&self, w: IdD) {
        if cfg!(debug_assertions) {
            self.path(w);
        }
    }
}

/// Element of the stack of ancestors of the current node, in [`ScriptGenerator::del`].
struct Ele<IdD, Idx, W> {
    /// id in the middle tree
    id: IdD,
    /// current child offset
    idx: Idx,
    /// Deferred deletions of its children (that have no moved or kept descendant).
    // TODO use a bitset to reduce mem.
    w: Vec<W>,
}

impl<IdD, Idx: num_traits::Zero, W> Ele<IdD, Idx, W> {
    fn new(id: IdD) -> Self {
        let idx = num_traits::zero();
        let w = vec![];
        Self { id, idx, w }
    }
}
impl<IdD, Idx: num_traits::PrimInt, W> Ele<IdD, Idx, W> {
    fn inc(mut self) -> Self {
        self.idx = self.idx + num_traits::one();
        self
    }
}

impl<IdD: Hash + Eq> InOrderNodes<IdD> {
    // TODO if both lists are ordered the same way, it could be done linearly without a set.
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

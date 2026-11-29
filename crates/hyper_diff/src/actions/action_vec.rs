use std::fmt::Debug;

use num_traits::ToPrimitive;

use hyperast::types::HyperAST;
use hyperast::types::NodeId;
use hyperast::types::NodeStoreExt;
use hyperast::types::{HyperType, Labeled, LendT};
use hyperast::types::{LabelStore, NodeStore};
use hyperast::types::{WithSerialization, WithStats};

use crate::tree::tree_path::TreePath;

use super::Actions;
use super::script_generator2::{Act, SimpleAction};

pub struct ActionsVec<A>(pub Vec<A>);

impl<A: Debug> Debug for ActionsVec<A> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("ActionsVec").field(&self.0).finish()
    }
}

impl<A> Default for ActionsVec<A> {
    fn default() -> Self {
        Self(Default::default())
    }
}

/// [`crate::actions::action_vec::print_action`]
pub fn actions_vec_f<P: TreePath<Item = HAST::Idx>, HAST>(
    f: &mut std::fmt::Formatter<'_>,
    v: &ActionsVec<SimpleAction<HAST::Label, P, HAST::IdN>>,
    stores: HAST,
    src: HAST::IdN,
    dst: HAST::IdN,
) -> std::fmt::Result
where
    HAST: Copy + HyperAST,
    for<'t> LendT<'t, HAST>: WithSerialization,
    for<'t> LendT<'t, HAST>: WithStats,
    HAST::IdN: Copy + NodeId<IdN = HAST::IdN> + Debug,
{
    for a in v.iter() {
        print_action(f, src, dst, stores, a)?;
    }
    Ok(())
}

fn format_action_pos<'store, P: TreePath<Item = HAST::Idx>, HAST>(
    ori: HAST::IdN,
    stores: HAST,
    a: &SimpleAction<HAST::Label, P, HAST::IdN>,
) -> String
where
    HAST: HyperAST,
    for<'t> LendT<'t, HAST>: WithSerialization + WithStats,
    HAST::IdN: Copy,
    HAST::IdN: NodeId<IdN = HAST::IdN> + Debug,
{
    // TODO make whole thing more specific to a path in a tree
    let mut end = None;
    // struct ItLast<T, It: Iterator<Item = T>> {
    //     tmp: Option<T>,
    //     it: It,
    // }

    // impl<T, It: Iterator<Item = T>> ItLast<T, It> {
    //     fn new(it: It) -> Self {
    //         Self { it, tmp: None }
    //     }
    //     fn end(self) -> Option<T> {
    //         self.tmp
    //     }
    // }

    // impl<T, It: Iterator<Item = T>> Iterator for ItLast<T, It> {
    //     type Item = T;

    //     fn next(&mut self) -> Option<Self::Item> {
    //         todo!()
    //     }
    // }

    struct A<'a, T, It: Iterator<Item = T>> {
        curr: &'a mut Option<T>,
        it: It,
    }
    impl<T: Clone, It: Iterator<Item = T>> Iterator for A<'_, T, It> {
        type Item = T;

        fn next(&mut self) -> Option<Self::Item> {
            if self.curr.is_none() {
                let x = self.it.next()?;
                self.curr.replace(x.clone());
            }
            let x = self.it.next()?;
            self.curr.replace(x.clone())
        }
    }
    let mut it = A {
        curr: &mut end,
        it: a.path.ori.iter(),
    };
    type Pos = hyperast::position::file_and_range::Position<std::path::PathBuf, usize>;
    let p = {
        let of = hyperast::position::Offsets::from_iterator(&mut it).with_root(ori);
        let p = hyperast::position::PositionConverter::new(&of)
            .with_stores(&stores)
            .compute_pos_pre_order::<_, Pos>();
        p.range()
    };
    // let p = compute_range(ori, &mut it, stores);
    format!(
        "{:?} at {:?}",
        p,
        it.it.chain(end.into_iter()).collect::<Vec<_>>()
    )
}

pub(crate) fn print_action<P: TreePath<Item = HAST::Idx>, HAST>(
    f: &mut std::fmt::Formatter<'_>,
    src: HAST::IdN,
    dst: HAST::IdN,
    stores: HAST,
    a: &SimpleAction<HAST::Label, P, HAST::IdN>,
) -> std::fmt::Result
where
    HAST: Copy + HyperAST,
    for<'t> LendT<'t, HAST>: WithSerialization,
    for<'t> LendT<'t, HAST>: WithStats,
    HAST::IdN: Copy + NodeId<IdN = HAST::IdN> + Debug,
{
    use hyperast::types::WithChildren;
    type Pos = hyperast::position::file_and_range::Position<std::path::PathBuf, usize>;
    type Pos2<IdN, Idx> = hyperast::position::offsets_and_nodes::StructuralPosition<IdN, Idx>;
    match &a.action {
        Act::Delete {} => {
            let of = hyperast::position::Offsets::from_iterator(a.path.ori.iter()).with_root(src);
            let p2 = hyperast::position::PositionConverter::new(&of)
                .with_stores(&stores)
                .compute_pos_pre_order::<_, Pos2<HAST::IdN, HAST::Idx>>();
            let p = hyperast::position::PositionConverter::new(&of)
                .with_stores(&stores)
                .compute_pos_pre_order::<_, Pos>();
            // let p3 = hyperast::position::PositionConverter::new(&of)
            //     .with_stores(&stores)
            //     .compute_pos_pre_order::<_, hyperast::position::CompoundPositionPreparer<Pos, Pos2<HAST::IdN, HAST::Idx>>>();
            use hyperast::position::position_accessors::SolvedPosition;
            let mut fmtd_ty = String::new();
            let mut n = p2.node();
            loop {
                let t = stores.resolve_type(&n);
                if !t.is_supertype() {
                    fmtd_ty.push_str(t.as_static_str());
                    break;
                }
                fmtd_ty.push_str(t.as_static_str());
                fmtd_ty.push('/');
                n = stores.resolve(&n).child(&num_traits::zero()).unwrap();
            }
            let r = p.range();
            let l = stores
                .resolve(&n)
                .try_get_label()
                .map_or(Default::default(), |l| stores.label_store().resolve(l));
            writeln!(
                f,
                "Del {} file=\"{}\" line {} to {} {:?}",
                fmtd_ty,
                p.file().to_string_lossy(),
                r.start,
                r.end,
                l,
            )
        }
        Act::Update { new, before: _ } => {
            use hyperast::position::position_accessors::SolvedPosition;
            type P<IdN, Idx> = hyperast::position::CompoundPositionPreparer<Pos, Pos2<IdN, Idx>>;
            let of = hyperast::position::Offsets::from_iterator(a.path.ori.iter()).with_root(dst);
            writeln!(f, "Upd")?;
            let (p, p2) = hyperast::position::PositionConverter::new(&of)
                .with_stores(&stores)
                .compute_pos_pre_order::<_, P<HAST::IdN, HAST::Idx>>()
                .into();
            writeln!(
                f,
                " {} {:?}",
                stores.resolve_type(&p2.node()).as_static_str(),
                stores.label_store().resolve(new),
            )?;
            writeln!(
                f,
                " {:?}",
                p.range() // compute_range(ori, &mut a.path.ori.iter(), stores)
            )
        }
        Act::Insert { sub } => {
            write!(f, "Ins {}", stores.resolve_type(sub).as_static_str())?;
            writeln!(f, " {}", format_action_pos(dst, stores, a))
        }
        Act::Move { from } => {
            let fmtd_ty = {
                let mut e = src;
                let mut node = stores.node_store().resolve(&src);
                for x in from.ori.iter() {
                    e = node.child(&x).unwrap();
                    node = stores.node_store().resolve(&e);
                }
                // stores.resolve_type(&e).to_string()
                let mut fmtd_ty = String::new();
                loop {
                    let t = stores.resolve_type(&e);
                    if !t.is_supertype() {
                        fmtd_ty.push_str(t.as_static_str());
                        break;
                    }
                    fmtd_ty.push_str(t.as_static_str());
                    fmtd_ty.push('/');
                    e = stores
                        .node_store()
                        .resolve(&e)
                        .child(&num_traits::zero())
                        .unwrap();
                }
                fmtd_ty
            };
            write!(f, "Mov")?;
            write!(f, " {}", fmtd_ty)?;
            writeln!(f, " {:?}", {
                let of = hyperast::position::Offsets::from_iterator(from.ori.iter()).with_root(src);
                let p = hyperast::position::PositionConverter::new(&of)
                    .with_stores(&stores)
                    .compute_pos_pre_order::<_, Pos>();
                p.range()
            },)?;
            writeln!(
                f,
                " {}",
                // compute_range(ori, &mut from.ori.iter(), stores),
                format_action_pos(dst, stores, a)
            )
        }
        Act::MovUpd { from, new } => writeln!(
            f,
            "MovUpd {:?} {:?} {:?} {}",
            {
                let mut e = src;
                let mut node = stores.node_store().resolve(&src);
                for x in from.ori.iter() {
                    e = node.child(&x).unwrap();
                    node = stores.node_store().resolve(&e);
                }
                stores.resolve_type(&e).to_string()
            },
            stores.label_store().resolve(new),
            {
                let of = hyperast::position::Offsets::from_iterator(from.ori.iter()).with_root(src);
                let p = hyperast::position::PositionConverter::new(&of)
                    .with_stores(&stores)
                    .compute_pos_pre_order::<_, Pos>();
                p.range()
            },
            // compute_range(ori, &mut from.ori.iter(), stores),
            format_action_pos(dst, stores, a)
        ),
    }
}

impl<A> Actions for ActionsVec<A> {
    fn len(&self) -> usize {
        self.0.len()
    }
}
impl<A> ActionsVec<A> {
    pub fn iter(&self) -> impl Iterator<Item = &A> + '_ {
        self.0.iter()
    }
    pub fn iter_mut(&mut self) -> impl Iterator<Item = &mut A> + '_ {
        self.0.iter_mut()
    }
}

pub trait TestActions<A> {
    fn has_actions(&self, items: &[A]) -> bool;
}

impl<A: Eq> TestActions<A> for ActionsVec<A> {
    fn has_actions(&self, items: &[A]) -> bool {
        items.iter().all(|x| self.0.contains(x))
    }
}

impl<L: Debug, P: TreePath, I: Debug> ActionsVec<SimpleAction<L, P, I>> {
    pub(crate) fn push(&mut self, action: SimpleAction<L, P, I>) {
        self.0.push(action)
    }
    pub(crate) fn get(&self, i: usize) -> Option<&SimpleAction<L, P, I>> {
        self.0.get(i)
    }

    pub(crate) fn new() -> Self {
        Self(Default::default())
    }
    pub(crate) fn extend<II: IntoIterator<Item = SimpleAction<L, P, I>>>(&mut self, action: II) {
        self.0.extend(action)
    }
}

// // pub trait BuildableTree<T: Tree> {
// //     fn build(t: T::Type, l: T::Label, cs: Vec<T::TreeId>) -> T;
// // }

/// Apply all `actions`, in order, see [`apply_action`].
///
/// WARN for now it is very inneficient because it completly rebuilds the path to the root for each action,
/// most likely it would need a temporary structure.
/// Also actions are applied in order, thus there is a single way of applying actions.
/// It might not have enough info to it flexibly, action_tree could definetly be more flexible.
pub fn apply_actions<T, S, P>(
    actions: ActionsVec<SimpleAction<T::Label, P, T::TreeId>>,
    root: &mut Vec<T::TreeId>,
    node_store: &mut S,
) where
    P: TreePath<Item = T::ChildIdx> + Debug,
    T: hyperast::types::TypedTree,
    T::Label: Debug + Copy,
    T::TreeId: Debug + Copy + NodeId<IdN = T::TreeId>,
    T::ChildIdx: Debug + Copy,
    S: NodeStoreExt<T>,
{
    for a in actions.iter() {
        apply_action(a, root, node_store);
    }
}

/// Apply one action, as generated by [`super::script_generator2::ScriptGenerator`],
/// on the *current* state of the tree.
///
/// Nodes are immutable (and potentially shared), so applying an action rebuilds the modified
/// node and all its ancestors, the previous versions are left untouched in the store.
///
/// `roots` is the forest of the "middle" tree, the result is usually its last element.
/// Paths (`mid`) are made of the index of a root in `roots` followed by offsets of children,
/// and are relative to the state of the tree right before the action is applied:
/// - [`Act::Insert`]: `path.mid` is where the new node is inserted. The inserted node is created
///   *without children* from `sub`, as its children are inserted by following actions.
///   Inserting at `[roots.len()]` adds a new root.
/// - [`Act::Delete`]: removes the node at `path.mid` and its whole subtree.
///   Deleting a root keeps its slot in `roots` (as for a move) because the paths of the following
///   actions rely on the position of the roots, only the last root is the resulting tree.
/// - [`Act::Update`]: relabels the node at `before.mid`, its type and children are kept.
///   It is applied before the node is possibly moved by a following action.
/// - [`Act::Move`]: removes the node at `from.mid` then inserts it at `path.mid`,
///   so `path.mid` has to take the removal into account.
///   Moving a root keeps the root in `roots`, as it is the base of the following actions.
/// - [`Act::MovUpd`]: a move that also relabels the node.
///
/// # Panics
///
/// If a path does not exist in the current tree, which means the actions do not
/// apply to the given tree.
pub fn apply_action<T, S, P>(
    a: &SimpleAction<T::Label, P, T::TreeId>,
    roots: &mut Vec<T::TreeId>,
    s: &mut S,
) where
    P: TreePath<Item = T::ChildIdx> + Debug,
    T: hyperast::types::TypedTree,
    T::Label: Debug + Copy,
    T::TreeId: Debug + Copy + NodeId<IdN = T::TreeId>,
    T::ChildIdx: Debug + Copy,
    S: NodeStoreExt<T>,
{
    log::trace!("{:?}", a);
    let to_vec = |p: &P| -> Vec<usize> { p.iter().map(|i| i.to_usize().unwrap()).collect() };
    match &a.action {
        Act::Delete {} => {
            remove_at::<T, S>(s, roots, &to_vec(&a.path.mid));
        }
        Act::Insert { sub } => {
            let node = s.build_then_insert(*sub, None, None, vec![]);
            insert_at::<T, S>(s, roots, &to_vec(&a.path.mid), node);
        }
        Act::Update { new, before } => {
            update_at::<T, S>(s, roots, &to_vec(&before.mid), *new);
        }
        Act::Move { from } => {
            let node = remove_at::<T, S>(s, roots, &to_vec(&from.mid));
            insert_at::<T, S>(s, roots, &to_vec(&a.path.mid), node);
        }
        Act::MovUpd { from, new } => {
            let node = remove_at::<T, S>(s, roots, &to_vec(&from.mid));
            let node = relabel::<T, S>(s, node, *new);
            insert_at::<T, S>(s, roots, &to_vec(&a.path.mid), node);
        }
    }
}

fn rebuild<T, S>(s: &mut S, id: T::TreeId, cs: Vec<T::TreeId>) -> T::TreeId
where
    T: hyperast::types::TypedTree,
    S: NodeStoreExt<T>,
{
    s.build_then_insert(id, None, None, cs)
}

fn relabel<T, S>(s: &mut S, id: T::TreeId, new: T::Label) -> T::TreeId
where
    T: hyperast::types::TypedTree,
    S: NodeStoreExt<T>,
{
    let cs = s.children_of(&id);
    s.build_then_insert(id, None, Some(Some(new)), cs)
}

/// Rebuild `node` and the nodes on `parent_path` (offsets from `node`),
/// after applying `edit` on the children of the last one.
fn edit_children<T, S, R>(
    s: &mut S,
    node: T::TreeId,
    parent_path: &[usize],
    edit: impl FnOnce(&mut S, &mut Vec<T::TreeId>) -> R,
) -> (T::TreeId, R)
where
    T: hyperast::types::TypedTree,
    T::TreeId: Copy,
    S: NodeStoreExt<T>,
{
    let mut cs = s.children_of(&node);
    let r = if let Some((i, rest)) = parent_path.split_first() {
        let child = *cs
            .get(*i)
            .unwrap_or_else(|| panic!("no child at offset {i}, the node has {}", cs.len()));
        let (child, r) = edit_children::<T, S, R>(s, child, rest, edit);
        cs[*i] = child;
        r
    } else {
        edit(s, &mut cs)
    };
    (rebuild::<T, S>(s, node, cs), r)
}

/// Remove the node at `path`, returns it.
/// A root (path of length one) is returned but its slot is left in `roots`.
fn remove_at<T, S>(s: &mut S, roots: &mut [T::TreeId], path: &[usize]) -> T::TreeId
where
    T: hyperast::types::TypedTree,
    T::TreeId: Copy,
    S: NodeStoreExt<T>,
{
    let (&fp, path) = path.split_first().expect("empty path");
    let root = *roots
        .get(fp)
        .unwrap_or_else(|| panic!("no root {fp}, there are {}", roots.len()));
    let Some((&i, parent_path)) = path.split_last() else {
        return root;
    };
    let (root, removed) = edit_children::<T, S, _>(s, root, parent_path, |_, cs| {
        assert!(
            i < cs.len(),
            "no child to remove at offset {i}, the node has {}",
            cs.len()
        );
        cs.remove(i)
    });
    roots[fp] = root;
    removed
}

/// Insert `node` at `path`, a path of length one adds a new root.
fn insert_at<T, S>(s: &mut S, roots: &mut Vec<T::TreeId>, path: &[usize], node: T::TreeId)
where
    T: hyperast::types::TypedTree,
    T::TreeId: Copy,
    S: NodeStoreExt<T>,
{
    let (&fp, path) = path.split_first().expect("empty path");
    let Some((&i, parent_path)) = path.split_last() else {
        assert_eq!(fp, roots.len(), "can only add a root after the last one");
        roots.push(node);
        return;
    };
    let root = *roots
        .get(fp)
        .unwrap_or_else(|| panic!("no root {fp}, there are {}", roots.len()));
    let (root, ()) = edit_children::<T, S, _>(s, root, parent_path, |_, cs| {
        assert!(
            i <= cs.len(),
            "cannot insert at offset {i}, the node has {}",
            cs.len()
        );
        cs.insert(i, node)
    });
    roots[fp] = root;
}

/// Change the label of the node at `path`.
fn update_at<T, S>(s: &mut S, roots: &mut [T::TreeId], path: &[usize], new: T::Label)
where
    T: hyperast::types::TypedTree,
    T::TreeId: Copy,
    S: NodeStoreExt<T>,
{
    let (&fp, path) = path.split_first().expect("empty path");
    let root = *roots
        .get(fp)
        .unwrap_or_else(|| panic!("no root {fp}, there are {}", roots.len()));
    let Some((&i, parent_path)) = path.split_last() else {
        roots[fp] = relabel::<T, S>(s, root, new);
        return;
    };
    let (root, ()) = edit_children::<T, S, _>(s, root, parent_path, |s, cs| {
        let child = *cs.get(i).unwrap_or_else(|| {
            panic!(
                "no child to update at offset {i}, the node has {}",
                cs.len()
            )
        });
        cs[i] = relabel::<T, S>(s, child, new);
    });
    roots[fp] = root;
}

use std::hash::Hash;

use num::ToPrimitive;

use crate::types::{HyperType, NodeId};


#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CompressedNode<NodeId, LabelId, Type> {
    Type(Type),
    Label { label: LabelId, kind: Type },
    Children2 { children: [NodeId; 2], kind: Type },
    Children { children: Box<[NodeId]>, kind: Type },
    Spaces(LabelId),
}

impl<N, L, T> CompressedNode<N, L, T> {
    /// Picks the smallest variant fitting the content.
    ///
    /// NOTE the label is dropped if there are children.
    pub fn new(kind: T, label: Option<L>, children: Vec<N>) -> Self {
        if children.len() == 2 {
            let mut it = children.into_iter();
            Self::Children2 {
                kind,
                children: [it.next().unwrap(), it.next().unwrap()],
            }
        } else if !children.is_empty() {
            Self::Children {
                kind,
                children: children.into_boxed_slice(),
            }
        } else if let Some(label) = label {
            Self::Label { kind, label }
        } else {
            Self::Type(kind)
        }
    }

    fn children_slice(&self) -> &[N] {
        match self {
            CompressedNode::Children2 { children, .. } => children,
            CompressedNode::Children { children, .. } => children,
            _ => &[],
        }
    }
}

impl<N, L, T: HyperType + Copy + Hash + Eq> crate::types::Typed for CompressedNode<N, L, T> {
    type Type = T;

    fn get_type(&self) -> T {
        match self {
            CompressedNode::Type(kind) => *kind,
            CompressedNode::Label { label: _, kind } => *kind,
            CompressedNode::Children2 { children: _, kind } => *kind,
            CompressedNode::Children { children: _, kind } => *kind,
            CompressedNode::Spaces(_) => todo!("what is the generic version of Type::Spaces ?"),
        }
    }
}

impl<N, L: Eq, T> crate::types::Labeled for CompressedNode<N, L, T> {
    type Label = L;

    fn get_label_unchecked(&self) -> &L {
        self.try_get_label().expect("a node with a label")
    }

    fn try_get_label(&self) -> Option<&L> {
        match self {
            CompressedNode::Label { label, kind: _ } => Some(label),
            _ => None,
        }
    }
}

impl<'a, N: Eq + Clone + NodeId<IdN = N>, L, T> crate::types::CLending<'a, u16, N>
    for CompressedNode<N, L, T>
{
    type Children = crate::types::ChildrenSlice<'a, N>;
}

impl<N: Eq + Clone + NodeId<IdN = N>, L, T> crate::types::WithChildren for CompressedNode<N, L, T> {
    type ChildIdx = u16;

    fn child_count(&self) -> Self::ChildIdx {
        self.children_slice().len().to_u16().unwrap()
    }

    fn child(&self, idx: &Self::ChildIdx) -> Option<N> {
        self.children_slice().get(*idx as usize).cloned()
    }

    fn child_rev(&self, idx: &Self::ChildIdx) -> Option<N> {
        let cs = self.children_slice();
        let i = cs.len().checked_sub(1 + *idx as usize)?;
        cs.get(i).cloned()
    }

    fn children(
        &self,
    ) -> Option<crate::types::LendC<'_, Self, Self::ChildIdx, <Self::TreeId as NodeId>::IdN>> {
        Some(self.children_slice().into())
    }
}

impl<N, L, T> crate::types::Node for CompressedNode<N, L, T> {}
impl<N: NodeId + Eq, L, T> crate::types::Stored for CompressedNode<N, L, T> {
    type TreeId = N;
}

impl<N, L, T> crate::types::ErasedHolder for CompressedNode<N, L, T> {
    fn unerase_ref<U: 'static + Send + Sync>(&self, _tid: std::any::TypeId) -> Option<&U> {
        unimplemented!("CompressedNode should be deprecated anyway")
    }
}

impl<N, L, T> crate::store::nodes::PolyglotHolder for CompressedNode<N, L, T> {
    fn lang_id(&self) -> crate::store::nodes::LangId {
        unimplemented!()
    }
}

impl<N: NodeId<IdN = N> + Eq + Clone, L: Eq, T: Copy + Hash + Eq + HyperType> crate::types::Tree
    for CompressedNode<N, L, T>
where
    N::IdN: Copy,
{
    fn has_children(&self) -> bool {
        matches!(
            self,
            CompressedNode::Children2 { .. } | CompressedNode::Children { .. }
        )
    }

    fn has_label(&self) -> bool {
        matches!(self, CompressedNode::Label { .. })
    }
}


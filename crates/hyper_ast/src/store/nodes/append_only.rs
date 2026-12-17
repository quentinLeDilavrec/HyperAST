//! A node store with location-encoded ids, in the style of the `append_only` example of `legion`.
//!
//! Nodes are never removed nor moved, so the id of a node *is* its location, `(archetype, index)`:
//! there is no id-to-location map, no generation, and reading a component is
//! `archetypes[a]`, then the column of the type, then `[i]`.
//! Nodes with the same set of component types share an archetype, and each component type has a
//! typed column in it, i.e., components of a same type are contiguous.
//!
//! Deduplication is internal to the store (see [`NodeStore::prepare_insertion`]),
//! like the `bevy_ecs`, `hecs` and `boxed_components` backends.
pub mod dyn_builder;
mod inner;
pub mod storage;
mod world;

pub use inner::{
    HashedNodeRef, LangMark, NodeIdentifier, NodeStore, NodeStoreInner, PendingInsert,
    PreparedVacant,
};
pub use inner::{eq_node, eq_node_cs, eq_space};

pub use storage::{BothByHeight, ByHeight, Col, DedupByHeight, HeightSplit, Policy, VecPolicy};
pub use world::AppendId;

/// Any component, see [`Compo`](crate::store::nodes::Compo)
pub use crate::store::nodes::Compo as Component;

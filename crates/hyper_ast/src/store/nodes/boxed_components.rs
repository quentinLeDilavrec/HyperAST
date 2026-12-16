//! A deliberately simple node store, meant as a baseline for performance and correctness.
//!
//! Each node owns a `HashMap` from the `TypeId` of a component to a boxed component.
//! There is no archetype, no column and no sharing of layouts between nodes.
//!
//! See [`bevy_ecs`](crate::store::nodes::bevy_ecs), [`hecs`](crate::store::nodes::hecs) and
//! [`legion`](crate::store::nodes::legion) for the ECS based backends.
mod boxing;
pub mod dyn_builder;
mod inner;

pub use inner::{
    HashedNodeRef, LangMark, NodeIdentifier, NodeStore, NodeStoreInner, PendingInsert,
    PreparedVacant,
};
pub use inner::{eq_node, eq_node_cs, eq_space};

/// Any component, see [`Compo`](crate::store::nodes::Compo)
pub use crate::store::nodes::Compo as Component;

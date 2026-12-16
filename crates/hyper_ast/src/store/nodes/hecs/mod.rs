//! Node store backed by `hecs`,
//! see [`bevy_ecs`](crate::store::nodes::bevy_ecs) and [`legion`](crate::store::nodes::legion) for the other ECS backends.
mod inner;

pub use inner::{
    HashedNodeRef, LangMark, NodeIdentifier, NodeStore, NodeStoreInner, PendingInsert,
    PreparedVacant,
};

pub use ::hecs::Component;

pub mod dyn_builder;
pub use inner::{eq_node, eq_node_cs};
pub use inner::eq_space;

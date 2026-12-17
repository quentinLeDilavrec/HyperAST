mod inner;

pub use inner::{
    HashedNodeRef, LangMark, NodeIdentifier, NodeStore, NodeStoreInner, PendingInsert,
    PreparedVacant,
};

pub use bevy_ecs::component::Component;

pub mod dyn_builder;
pub use inner::eq_space;
pub use inner::{eq_node, eq_node_cs};

use std::any::{Any, TypeId};
use std::collections::HashMap;

/// The components of a node, at most one per type.
#[derive(Default)]
pub struct ErasedMap(HashMap<TypeId, Box<dyn Any + Send + Sync>>);

impl ErasedMap {
    /// Replaces the component of the same type, if any.
    pub fn insert<T: 'static + Send + Sync>(&mut self, component: T) {
        self.0.insert(TypeId::of::<T>(), Box::new(component));
    }

    pub fn get<T: 'static + Send + Sync>(&self) -> Option<&T> {
        self.0.get(&TypeId::of::<T>())?.downcast_ref()
    }

    pub fn has<T: 'static + Send + Sync>(&self) -> bool {
        self.0.contains_key(&TypeId::of::<T>())
    }
}

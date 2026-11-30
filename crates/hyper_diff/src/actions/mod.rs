pub mod action_tree;
pub mod action_vec;
pub mod script_generator;
pub mod script_generator_paths;

pub trait Actions {
    fn len(&self) -> usize;
    fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

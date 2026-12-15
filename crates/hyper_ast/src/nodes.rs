use crate::impact::serialize::{Keyed, MySerialize};

pub trait RefContainer {
    type Result;
    fn check<U: MySerialize + Keyed<usize>>(&self, rf: U) -> Self::Result;
}

pub type HashSize = u32;

mod compressed;
mod indented;
mod pretty;
mod simple;
mod space;
mod util;

pub use compressed::CompressedNode;
pub use indented::*;
pub use pretty::*;
pub use simple::*;
pub use space::Space;
pub use util::IoOut;

#[cfg(test)]
use util::escape;

#[cfg(test)]
mod tests;

pub use ::hashbrown::{hash_map, hash_map::HashMap, hash_set, hash_set::HashSet};

/// FxHash, fast and not DoS resistant, used wherever a default hasher is needed
pub type DefaultHashBuilder = ::rustc_hash::FxBuildHasher;

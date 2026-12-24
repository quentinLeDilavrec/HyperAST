use std::fmt::Debug;

use crate::PatternId;
use crate::Precomps;
use crate::indexed;
use crate::indexed::StepId;
use crate::utils::SafeUpcast;

/// The compiled form of a single pattern of the query: a slice of the steps
/// array plus the byte range of the pattern's source text.
///
/// Mirrors tree-sitter's `QueryPattern`/`TSQueryStep` bounds. The fields are
/// public so that a different query compiler can produce them; see the
/// container `Patterns` which indexes into this type.
#[derive(Clone, Debug)]
pub struct QueryPattern {
    pub steps: crate::Slice<StepId>,
    pub start_byte: u32,
    pub end_byte: u32,
    #[allow(dead_code)] // TODO
    pub is_non_local: bool,
}

impl QueryPattern {
    pub(crate) fn adapt(mut self, offset: StepId, byte_offset: u32) -> QueryPattern {
        self.steps.offset += offset;
        self.start_byte += byte_offset;
        self.end_byte += byte_offset;
        self
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.steps.length.0 == 1
    }
}

impl From<&crate::ffi_extra::QueryPattern> for QueryPattern {
    fn from(value: &crate::ffi_extra::QueryPattern) -> Self {
        let f = |x| indexed::StepId::new(x as u16);
        Self {
            steps: super::Slice::new(f(value.steps.offset), f(value.steps.length)),
            start_byte: value.start_byte,
            end_byte: value.end_byte,
            is_non_local: value.is_non_local,
        }
    }
}

/// One entry of the pattern map: the root step at which a pattern starts,
/// the pattern it belongs to, whether it is rooted, and its precomputed
/// value.
///
/// The pattern map is ordered by root symbol (wildcard-rooted patterns
/// first, then stable by root symbol), which is what [`crate::Query`]'s
/// pattern search relies on. The fields are public so that a different
/// query compiler can produce them; see the container `PatternMap` which
/// indexes into this type.
#[derive(Clone, Debug)]
pub struct PatternEntry {
    pub step_index: StepId,
    pub pattern_index: PatternId,
    pub is_rooted: bool,
    pub precomputed: Precomps,
}
impl PatternEntry {
    pub(crate) fn precomputed(&self) -> Option<Precomps> {
        (self.precomputed != 0).then_some(self.precomputed)
    }
}

impl From<&crate::ffi_extra::TSPatternEntry> for PatternEntry {
    fn from(value: &crate::ffi_extra::TSPatternEntry) -> Self {
        Self {
            step_index: StepId::new(value.step_index),
            pattern_index: PatternId::new(value.pattern_index.to()),
            is_rooted: value.is_rooted,
            precomputed: Default::default(),
        }
    }
}

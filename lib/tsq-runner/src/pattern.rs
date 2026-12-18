use std::fmt::Debug;

use crate::PatternId;
use crate::Precomps;
use crate::indexed;
use crate::indexed::PredStepId;
use crate::indexed::StepId;
use crate::utils::Array;
use crate::utils::SafeUpcast;

#[derive(Clone, Debug)]
pub(crate) struct QueryPattern {
    pub(crate) steps: crate::Slice<StepId>,
    predicate_steps: crate::Slice<indexed::PredStepId>,
    pub(crate) start_byte: u32,
    end_byte: u32,
    #[allow(dead_code)] // TODO
    is_non_local: bool,
}

impl QueryPattern {
    pub(crate) fn adapt(mut self, offset: StepId, byte_offset: u32) -> QueryPattern {
        self.steps.offset += offset;
        self.start_byte += byte_offset;
        self.end_byte += byte_offset;
        if self.predicate_steps.length != PredStepId::new(0) {
            todo!() // Not even sure if predicate_steps matter at this point
        }
        self
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.steps.length == StepId::new(1)
    }
}

impl From<&crate::ffi_extra::QueryPattern> for QueryPattern {
    fn from(value: &crate::ffi_extra::QueryPattern) -> Self {
        // let offset = indexed::StepId::new(value.offset as u16);
        // let length = indexed::StepId::new(value.length as u16);
        let f = |x| indexed::StepId::new(x as u16);
        let g = |x| indexed::PredStepId::new(x as u16);
        Self {
            steps: super::Slice::new(f(value.steps.offset), f(value.steps.length)),
            predicate_steps: super::Slice::new(
                g(value.predicate_steps.offset),
                g(value.predicate_steps.length),
            ),
            start_byte: value.start_byte,
            end_byte: value.end_byte,
            is_non_local: value.is_non_local,
        }
    }
}

#[derive(Clone, Debug)]
pub(crate) struct PatternEntry {
    pub(crate) step_index: StepId,
    pub(crate) pattern_index: PatternId,
    pub(crate) is_rooted: bool,
    pub(crate) precomputed: Precomps,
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

impl From<&Array<crate::ffi_extra::TSPatternEntry>> for Vec<PatternEntry> {
    fn from(val: &Array<crate::ffi_extra::TSPatternEntry>) -> Self {
        val.iter().map(|x| x.into()).collect()
    }
}

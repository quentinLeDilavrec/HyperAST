use std::ops::AddAssign;
use std::ops::SubAssign;

use crate::MAX_STEP_CAPTURE_COUNT;
use crate::PATTERN_DONE_MARKER;
use crate::Symbol;
use crate::ffi;
use crate::indexed::CaptureId;
use crate::indexed::StepId;
use crate::utils::Array;
use crate::utils::SafeUpcast;

/// One instruction of the compiled pattern automaton: either the "done"
/// marker ending a pattern's steps, or a state that matches a node of
/// `symbol` (with an optional supertype, field and captures).
///
/// The layout mirrors tree-sitter's `TSQueryStep`, so a different query
/// compiler can emit steps with the same values as [`crate::Query::new`]. It
/// is exposed because the public containers
/// [`crate::from_parts_prelude::Steps`] index into it.
///
/// # Constructing steps
///
/// Not all field combinations are meaningful; a step is a "done" marker when
/// `depth == u16::MAX`, otherwise it matches a node of `symbol`. `capture_ids`
/// holds the captures of the step as a `NONE`-terminated run:
/// `CaptureId(u16::MAX)` ends the run, and the third slot doubles as the
/// immediate predicate index when the step's `bit_field` has the
/// `is_immediate_pred` flag set.
#[derive(Clone, Debug)]
pub struct QueryStep {
    // optional when done variant
    pub symbol: Symbol,
    // optional
    pub supertype_symbol: Symbol,
    // optional
    pub field: ffi::TSFieldId,
    // optional
    pub capture_ids: [CaptureId; MAX_STEP_CAPTURE_COUNT],
    // done variant marker
    pub depth: u16,
    // optional, mandatory when dead_end or pass_through
    pub alternative_index: StepId,
    // optional
    pub negated_field_list_id: u16, // TODO use a custom id
    /// bitfield corresponding to the 9 following flags
    ///
    pub bit_field: u16,
    // is_named: 1,
    // is_immediate: 1,
    // is_last_child: 1,
    // is_pass_through: 1,
    // is_dead_end: 1,
    // is_inside_alternation: 1,
    // contains_captures: 1,
    // root_pattern_guaranteed: 1,
    // parent_pattern_guaranteed: 1,
    // is_missing: 1,
    // alternative_is_skip: 1,
}

impl QueryStep {
    pub(crate) fn capture_ids(&self) -> impl Iterator<Item = CaptureId> + '_ {
        self.capture_ids
            .iter()
            .take_while(|c| **c != super::indexed::CaptureId::NONE)
            .copied()
    }
    pub(crate) fn has_capture_ids(&self) -> bool {
        self.capture_ids[0] != CaptureId::NONE
    }

    pub(crate) fn done(&self) -> bool {
        self.depth == PATTERN_DONE_MARKER
    }

    pub(crate) fn depth(&self) -> u32 {
        assert!(!self.done());
        self.depth as u32
    }

    pub(crate) fn alternative_index(&self) -> Option<StepId> {
        (self.alternative_index != StepId::NONE).then_some(self.alternative_index)
    }

    pub(crate) fn negated_field_list_id(&self) -> Option<u16> {
        (self.negated_field_list_id > 0).then_some(self.negated_field_list_id)
    }

    pub(crate) fn supertype_symbol(&self) -> Option<crate::Symbol> {
        use crate::Symbol;
        (self.supertype_symbol != Symbol::END).then_some(self.supertype_symbol)
    }
    pub(crate) fn is_wildcard(&self) -> bool {
        use crate::Symbol;
        self.symbol == Symbol::WILDCARD_SYMBOL
    }

    pub(crate) fn is(&self, symbol: crate::Symbol) -> bool {
        symbol == self.symbol
    }

    pub(crate) fn field(&self) -> Option<ffi::TSFieldId> {
        (self.field > 0).then_some(self.field)
    }

    pub(crate) fn constrained(&self, field: ffi::TSFieldId) -> bool {
        !self.field > 0 || field == self.field
    }

    pub(crate) fn immediate_pred(&self) -> Option<u16> {
        self.has_immediate_pred().then_some(
            if self.capture_ids[1] == super::indexed::CaptureId::NONE {
                self.capture_ids[2].0
            } else {
                if cfg!(debug_assertions) {
                    log::error!("{:?}", self);
                }
                return None;
                // unreachable!()
            },
        )
    }

    pub(crate) fn set_immediate_pred(&mut self, i: u32) -> bool {
        if self.has_immediate_pred() {
            return true;
        }
        assert_eq!(self.capture_ids[1], CaptureId::NONE);
        self.capture_ids[2] = CaptureId::new(i);
        self.bit_field |= StepFlags::is_immediate_pred;
        self.bit_field &=
            !(StepFlags::root_pattern_guaranteed | StepFlags::parent_pattern_guaranteed);
        false
    }

    pub(crate) fn normed_alternative_index(&self, stepid: StepId) -> Option<i16> {
        self.alternative_index().map(|x| x.sub(stepid))
    }

    pub(crate) fn remap_negative_fields(&mut self, neg_map: &[u16]) {
        let Some(i) = self.negated_field_list_id() else {
            return;
        };
        self.negated_field_list_id = neg_map[i as usize];
    }

    pub(crate) fn remap_imm_pred(&mut self, imm_pred_offset: usize) {
        if !self.has_immediate_pred() {
            return;
        }
        if self.capture_ids[1] == super::indexed::CaptureId::NONE {
            assert!(imm_pred_offset < u16::MAX as usize);
            self.capture_ids[2].0 = self.capture_ids[2]
                .0
                .checked_add(imm_pred_offset as u16)
                .unwrap();
        } else {
            unreachable!()
        }
    }
}

impl QueryStep {
    pub fn adapt(mut self, old: StepId, new: StepId) -> QueryStep {
        if self.alternative_index().is_some() {
            self.alternative_index.sub_assign(old);
            self.alternative_index.add_assign(new);
        }
        self
    }

    pub(crate) fn remap_captures(&mut self, map: &[CaptureId]) {
        for c in &mut self.capture_ids {
            if *c == CaptureId::NONE {
                break;
            }
            *c = map[c.to_usize()];
        }
    }
}

impl StepId {
    fn sub(&self, o: Self) -> i16 {
        self.0 as i16 - o.0 as i16
    }
}

impl QueryStep {
    pub(crate) fn is_named(&self) -> bool {
        self.bit_field & StepFlags::is_named != 0
    }
    pub(crate) fn is_immediate(&self) -> bool {
        self.bit_field & StepFlags::is_immediate != 0
    }
    pub(crate) fn is_last_child(&self) -> bool {
        self.bit_field & StepFlags::is_last_child != 0
    }
    pub(crate) fn is_pass_through(&self) -> bool {
        self.bit_field & StepFlags::is_pass_through != 0
    }
    pub(crate) fn is_dead_end(&self) -> bool {
        self.bit_field & StepFlags::is_dead_end != 0
    }
    pub(crate) fn is_inside_alternation(&self) -> bool {
        self.bit_field & StepFlags::is_inside_alternation != 0
    }
    pub(crate) fn contains_captures(&self) -> bool {
        self.bit_field & StepFlags::contains_captures != 0
    }
    pub(crate) fn root_pattern_guaranteed(&self) -> bool {
        self.bit_field & StepFlags::root_pattern_guaranteed != 0
    }
    pub(crate) fn parent_pattern_guaranteed(&self) -> bool {
        self.bit_field & StepFlags::parent_pattern_guaranteed != 0
    }
    pub(crate) fn is_missing(&self) -> bool {
        self.bit_field & StepFlags::is_missing != 0
    }
    /// The `alternative_index` of this step is the forward skip of a `?` or `*` quantifier.
    pub(crate) fn alternative_is_skip(&self) -> bool {
        self.bit_field & StepFlags::alternative_is_skip != 0
    }
    pub(crate) fn has_immediate_pred(&self) -> bool {
        self.bit_field & StepFlags::is_immediate_pred != 0
    }
}

pub(crate) struct StepFlags {
    // is_named: 1,
    // is_immediate: 1,
    // is_last_child: 1,
    // is_pass_through: 1,
    // is_dead_end: 1,
    // is_inside_alternation: 1,
    // contains_captures: 1,
    // root_pattern_guaranteed: 1,
    // parent_pattern_guaranteed: 1,
    // is_missing: 1,
    // alternative_is_skip: 1,
}
#[allow(non_upper_case_globals)]
impl StepFlags {
    const is_named: u16 = 1 << 0;
    const is_immediate: u16 = 1 << 1;
    const is_last_child: u16 = 1 << 2;
    const is_pass_through: u16 = 1 << 3;
    const is_dead_end: u16 = 1 << 4;
    const is_inside_alternation: u16 = 1 << 5;
    const contains_captures: u16 = 1 << 6;
    const root_pattern_guaranteed: u16 = 1 << 7;
    const parent_pattern_guaranteed: u16 = 1 << 8;
    const is_missing: u16 = 1 << 9;
    const alternative_is_skip: u16 = 1 << 10;
    const is_immediate_pred: u16 = 1 << 11;
}

impl From<&crate::ffi_extra::TSQueryStep> for QueryStep {
    fn from(x: &crate::ffi_extra::TSQueryStep) -> Self {
        let capture_ids = [
            CaptureId::new(x.capture_ids[0].to()),
            CaptureId::new(x.capture_ids[1].to()),
            CaptureId::new(x.capture_ids[2].to()),
        ];
        let negated_field_list_id;
        let mut r = 0;
        if x.is_named() {
            r |= StepFlags::is_named;
        }
        if x.is_immediate() {
            r |= StepFlags::is_immediate;
        }
        if x.is_last_child() {
            r |= StepFlags::is_last_child;
        }
        if x.depth == PATTERN_DONE_MARKER {
            assert!(!x.is_pass_through());
            assert!(!x.is_dead_end());
            negated_field_list_id = x.negated_field_list_id;
        } else if x.is_pass_through() {
            r |= StepFlags::is_pass_through;
            assert_eq!(0, x.negated_field_list_id);
            negated_field_list_id = 0;
        } else if x.is_dead_end() {
            r |= StepFlags::is_dead_end;
            assert_eq!(0, x.negated_field_list_id);
            negated_field_list_id = 0;
        } else {
            negated_field_list_id = x.negated_field_list_id;
        }

        // is_named: 1,
        // is_immediate: 1,
        // is_last_child: 1,
        // is_pass_through: 1,
        // is_dead_end: 1,
        // is_inside_alternation: 1,
        // contains_captures: 1,
        // root_pattern_guaranteed: 1,
        // parent_pattern_guaranteed: 1,
        // is_missing: 1,
        // alternative_is_skip: 1,
        if x.is_inside_alternation() {
            r |= StepFlags::is_inside_alternation;
        }
        if x.contains_captures() {
            r |= StepFlags::contains_captures;
        }
        if x.root_pattern_guaranteed() {
            r |= StepFlags::root_pattern_guaranteed;
        }
        if x.parent_pattern_guaranteed() {
            r |= StepFlags::parent_pattern_guaranteed;
        }
        if x.is_missing() {
            r |= StepFlags::is_missing;
        }
        if x.alternative_is_skip() {
            r |= StepFlags::alternative_is_skip;
        }
        let bit_field = r;
        QueryStep {
            symbol: Symbol::from_ts_symbol(x.symbol),
            supertype_symbol: Symbol::from_ts_symbol(x.supertype_symbol),
            field: x.field,
            capture_ids,
            depth: x.depth,
            alternative_index: StepId::new(x.alternative_index),
            negated_field_list_id,
            bit_field,
        }
    }
}

/// The byte offset, within the query source, at which a pattern's steps
/// start, together with the index of the pattern's first step.
///
/// Used to map patterns back to their source text (e.g. to extract the
/// immediate predicates of a pattern). One entry per pattern, in pattern
/// order, so a different query compiler can emit them alongside the patterns.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StepOffset {
    pub byte_offset: u32,
    pub step_index: StepId,
}

impl From<&Array<crate::ffi_extra::TSStepOffset>> for Vec<StepOffset> {
    fn from(val: &Array<crate::ffi_extra::TSStepOffset>) -> Self {
        val.iter()
            .map(|x| StepOffset {
                byte_offset: x.byte_offset,
                step_index: StepId::new(x.step_index),
            })
            .collect()
    }
}

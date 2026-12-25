use std::ops::AddAssign;

use num::ToPrimitive;

use crate::CaptureQuantifier;
use crate::Language;
use crate::PATTERN_DONE_MARKER;
use crate::PatternId;
use crate::Query;
use crate::QueryError;
use crate::QueryErrorKind;
use crate::TextPredicateCapture;
use crate::ffi;
use crate::immediate_preds::ImmediatePredicates;
use crate::indexed;
use crate::indexed::CaptureId;
use crate::indexed::EnabledPatternMap;
use crate::indexed::MappedPatternId;
use crate::indexed::StepId;
use crate::pattern::PatternEntry;
use crate::predicate::GeneralPredicates;
use crate::predicate::QueryPredicate;
use crate::predicate::{
    PerPatternBuilder, PropertyPredicates, PropertySettings, TextPredicateCaptures,
};
use crate::predicate_error;
use crate::step::StepOffset;
use crate::utils::Array;
use crate::utils::SafeUpcast;

/// Intermediate representation of the raw `TSQuery` layout, using the same
/// indexed types as [`Query`] so that `Query::from_parts` only has to
/// assemble them, without touching raw pointers.
///
/// Built by [`Query::new`] from the compiled tree-sitter query; a *different*
/// query compiler could build the same structs directly, which is the point
/// of exposing them.
///
/// # Invariants
///
/// - `pattern_map` is sorted by root symbol: wildcard-rooted patterns first
///   (stable), then the others sorted by their root step's symbol (stable).
/// - `steps[pattern_map[i].step_index]` is never a done marker (empty
///   patterns are removed from the map).
#[derive(Debug)]
pub struct CoreQuery {
    /// The steps of the compiled query automaton.
    pub steps: indexed::Steps,
    /// Root step → pattern map, ordered by root symbol (see invariants).
    pub pattern_map: indexed::PatternMap,
    /// One compiled pattern per [`PatternId`].
    pub patterns: indexed::Patterns,
    /// Byte offset in the source of each pattern's first step, in step order.
    pub step_offsets: Vec<StepOffset>,
    /// Concatenated negated field lists, indexed by step `negated_field_list_id`.
    pub negated_fields: indexed::NegatedFields,
    /// The grammar the query was compiled for, as an owned reference: `Query`
    /// keeps it for its whole lifetime and never dereferences it, releasing it
    /// when the query is dropped.
    pub language: Language,
    /// Number of enabled patterns whose root is a wildcard (kept first in
    /// `pattern_map`).
    pub wildcard_root_pattern_count: MappedPatternId,
}

impl CoreQuery {
    /// # SAFETY
    /// `query` must point to a valid, fully initialized `ffi_extra::TSQuery`
    /// (see the layout checks in `ffi_extra`), i.e. the cast of the pointer
    /// created by `init_tsquery`.
    unsafe fn from_raw(query: *mut super::ffi_extra::TSQuery) -> Self {
        // SAFETY: `query` is a valid `TSQuery` (see the layout checks in
        // `ffi_extra`). The language is copied once; the returned `CoreQuery`
        // owns that reference and releases it on drop (or hands it to the
        // `Query` built from it).
        let language: *const ffi::TSLanguage = unsafe { ffi::ts_language_copy((*query).language) };
        // SAFETY: properly copied out of the raw query, and released on drop.
        let language = unsafe { Language::from_raw(language) };
        // SAFETY: same validity guarantee; `language` is never dereferenced here.
        unsafe {
            Self::from_arrays(
                &(*query).steps,
                &(*query).pattern_map,
                &(*query).patterns,
                &(*query).step_offsets,
                &(*query).negated_fields,
                language,
            )
        }
    }

    /// Builds the core query from raw mirrors of tree-sitter's arrays, with no
    /// pointer manipulation of its own: the caller only hands it references to
    /// the arrays (creating those references from a live `TSQuery` is the
    /// unsafe part, done in [`Self::from_raw`]).
    ///
    /// # SAFETY
    /// Each `Array` must be a valid mirror of a tree-sitter array as checked in
    /// `ffi_extra`: either `contents == NULL` with `size == 0`, or `contents`
    /// pointing to `size` initialized elements. `language` is stored as-is and
    /// never dereferenced here; it may be NULL.
    unsafe fn from_arrays(
        raw_steps: &Array<super::ffi_extra::TSQueryStep>,
        raw_pattern_map: &Array<super::ffi_extra::TSPatternEntry>,
        raw_patterns: &Array<super::ffi_extra::QueryPattern>,
        raw_step_offsets: &Array<super::ffi_extra::TSStepOffset>,
        raw_negated_fields: &Array<ffi::TSFieldId>,
        language: Language,
    ) -> Self {
        let steps: indexed::Steps = raw_steps.into();
        let mut pattern_map: indexed::PatternMap = raw_pattern_map.into();
        let patterns: indexed::Patterns = raw_patterns.into();
        let step_offsets: Vec<StepOffset> = raw_step_offsets.into();
        let negated_fields: indexed::NegatedFields = raw_negated_fields.into();

        // remove empty patterns from pattern_map, they should never be matched by themselves
        for i in (0..pattern_map.len()).rev() {
            if steps[pattern_map[MappedPatternId(i as u16)].step_index].done() {
                pattern_map.remove(i);
            }
        }
        // tree-sitter's own count also includes the predicate-only patterns removed above
        // (their `done` step has the wildcard symbol), so recompute it on the cleaned `pattern_map`,
        // where the wildcard rooted patterns are sorted first.
        let wildcard_root_pattern_count = MappedPatternId(
            pattern_map
                .iter()
                .take_while(|e| steps[e.step_index].symbol == crate::Symbol::WILDCARD_SYMBOL)
                .count() as u16,
        );
        debug_assert!(
            pattern_map
                .after(wildcard_root_pattern_count)
                .all(|e| steps[e.step_index].symbol != crate::Symbol::WILDCARD_SYMBOL),
            "wildcard rooted patterns must come first"
        );
        debug_assert!(
            {
                let mut prev = 0;
                pattern_map.after(wildcard_root_pattern_count).all(|e| {
                    let sym = steps[e.step_index].symbol.to_u16();
                    let ok = sym >= prev;
                    prev = sym;
                    ok
                })
            },
            "non-wildcard patterns must be sorted by root symbol for `pattern_map_search`'s binary search"
        );

        CoreQuery {
            steps,
            pattern_map,
            patterns,
            step_offsets,
            negated_fields,
            language,
            wildcard_root_pattern_count,
        }
    }

    fn empty(language: Language) -> Self {
        CoreQuery {
            steps: indexed::Steps(vec![]),
            pattern_map: indexed::PatternMap(vec![]),
            patterns: indexed::Patterns(vec![]),
            step_offsets: Vec::new(),
            negated_fields: indexed::NegatedFields(vec![0]),
            language,
            wildcard_root_pattern_count: MappedPatternId(0),
        }
    }
}

/// Owning wrapper around the raw query, freed with `ts_query_delete` on drop.
///
/// Invariant: `self.0` is a valid, fully initialized `ffi::TSQuery` (see the
/// layout checks in `ffi_extra`). `CorePredicatesBuilder::build` deliberately
/// leaks it with `std::mem::forget` so that the `'static` capture names keep
/// pointing at valid memory.
struct TSQueryDrop(*mut ffi::TSQuery);

impl Drop for TSQueryDrop {
    fn drop(&mut self) {
        // SAFETY: `self.0` is a valid `TSQuery` created by `init_tsquery`.
        unsafe { ffi::ts_query_delete(self.0) }
    }
}

/// Intermediate representation of the predicates of the raw `TSQuery`: the
/// capture names and quantifiers plus the compiled predicate lists, using the
/// same types as [`Query`] so that [`Query::from_parts`] only has to
/// destructure them.
///
/// Built by [`Query::new`] from the compiled tree-sitter query; a *different*
/// query compiler could build the same structs directly, which is the point
/// of exposing them.
#[derive(Debug)]
pub struct CorePredicates {
    /// Names of the captures, in capture-id order, without the leading `@`.
    pub capture_names: Vec<Box<str>>,
    /// Per pattern, the quantifier of each capture (`Zero` for captures not
    /// present in that pattern), indexed `[pattern][capture]`.
    pub capture_quantifiers_vec: Vec<Vec<CaptureQuantifier>>,
    /// Per pattern, the text predicates (`#eq?`, `#match?`, ...) run when a
    /// match is found.
    pub text_predicates: TextPredicateCaptures,
    /// Per pattern, the property predicates (`#is?`, `#is-not?`, ...).
    pub property_predicates: PropertyPredicates,
    /// Per pattern, the property settings (`#set!`, ...).
    pub property_settings: PropertySettings,
    /// Per pattern, the general predicates (operators that are neither text,
    /// property nor setting predicates, e.g. `#not-any-of?`).
    pub general_predicates: GeneralPredicates,
}

impl CorePredicates {
    fn empty() -> Self {
        CorePredicates {
            capture_names: Vec::new(),
            capture_quantifiers_vec: Vec::new(),
            text_predicates: TextPredicateCaptures::empty(),
            property_predicates: PropertyPredicates::empty(),
            property_settings: PropertySettings::empty(),
            general_predicates: GeneralPredicates::empty(),
        }
    }
}

/// Builds the [`CorePredicates`] of a query.
///
/// Parsing happens in [`CorePredicatesBuilder::new`], which records the
/// immediate predicate calls of each pattern so that they can be compiled
/// later, as an opt-in step ([`CorePredicatesBuilder::compute_immediate_predicates`]),
/// before [`CorePredicatesBuilder::build`] produces the final
/// [`CorePredicates`].
struct CorePredicatesBuilder<'a> {
    source: &'a str,
    capture_names: Vec<Box<str>>,
    capture_quantifiers_vec: Vec<Vec<CaptureQuantifier>>,
    text_predicates: TextPredicateCaptures,
    property_predicates: PropertyPredicates,
    property_settings: PropertySettings,
    other_predicates: Vec<Vec<QueryPredicate>>,
    /// `rows[i]` is the source row of pattern `i`, for error messages.
    rows: Vec<usize>,
}

impl<'a> CorePredicatesBuilder<'a> {
    /// Parses the predicates of the query out of the raw `TSQuery`.
    fn new(ptr: TSQueryDrop, source: &'a str) -> Result<Self, QueryError> {
        let string_count = unsafe { ffi::ts_query_string_count(ptr.0) };
        let capture_count = unsafe { ffi::ts_query_capture_count(ptr.0) };
        let pattern_count = unsafe { ffi::ts_query_pattern_count(ptr.0) as usize };
        let mut capture_names = Vec::<&str>::with_capacity(capture_count as usize);
        let mut capture_quantifiers_vec = Vec::with_capacity(pattern_count as usize);
        let mut text_predicates_vec = PerPatternBuilder::with_patt_count(pattern_count);
        let mut property_predicates_vec = PerPatternBuilder::with_patt_count(pattern_count);
        let mut property_settings_vec = PerPatternBuilder::with_patt_count(pattern_count);
        let mut other_predicates_vec = PerPatternBuilder::with_patt_count(pattern_count);

        // Build a vector of strings to store the capture names.
        for i in 0..capture_count {
            unsafe {
                let mut length = 0u32;
                let name =
                    ffi::ts_query_capture_name_for_id(ptr.0, i, std::ptr::addr_of_mut!(length))
                        .cast::<u8>();
                let name = std::slice::from_raw_parts(name, length as usize);
                let name = std::str::from_utf8_unchecked(name);
                assert!(!capture_names.contains(&name));
                capture_names.push(name);
            }
        }

        // Build a vector to store capture quantifiers.
        for i in 0..pattern_count {
            let mut capture_quantifiers = Vec::with_capacity(capture_count as usize);
            for j in 0..capture_count {
                unsafe {
                    let quantifier = ffi::ts_query_capture_quantifier_for_id(ptr.0, i as u32, j);
                    capture_quantifiers.push(quantifier.into());
                }
            }
            capture_quantifiers_vec.push(capture_quantifiers);
        }

        // Build a vector of strings to represent literal values used in predicates.
        let string_values = (0..string_count)
            .map(|i| unsafe {
                let mut length = 0u32;
                let value =
                    ffi::ts_query_string_value_for_id(ptr.0, i, std::ptr::addr_of_mut!(length))
                        .cast::<u8>();
                let value = std::slice::from_raw_parts(value, length as usize);

                std::str::from_utf8_unchecked(value)
            })
            .collect::<Vec<_>>();

        // Build a vector of predicates for each pattern.
        let mut rows = Vec::with_capacity(pattern_count);
        for i in 0..pattern_count {
            let predicate_steps = unsafe {
                let mut length = 0u32;
                let raw_predicates = ffi::ts_query_predicates_for_pattern(
                    ptr.0,
                    i as u32,
                    std::ptr::addr_of_mut!(length),
                );
                if length > 0 {
                    std::slice::from_raw_parts(raw_predicates, length as usize)
                } else {
                    Default::default()
                }
            };

            let byte_offset = unsafe { ffi::ts_query_start_byte_for_pattern(ptr.0, i as u32) };
            let row = source
                .char_indices()
                .take_while(|(i, _)| *i < byte_offset as usize)
                .filter(|(_, c)| *c == '\n')
                .count();

            use ffi::TSQueryPredicateStepType as T;
            const TYPE_DONE: T = ffi::TSQueryPredicateStepTypeDone;
            const TYPE_CAPTURE: T = ffi::TSQueryPredicateStepTypeCapture;
            const TYPE_STRING: T = ffi::TSQueryPredicateStepTypeString;
            rows.push(row);

            text_predicates_vec.prep();
            property_predicates_vec.prep();
            property_settings_vec.prep();
            other_predicates_vec.prep();
            for p in predicate_steps.split(|s| s.type_ == TYPE_DONE) {
                if p.is_empty() {
                    continue;
                }

                if p[0].type_ != TYPE_STRING {
                    return Err(predicate_error(
                        row,
                        format!(
                            "Expected predicate to start with a function name. Got @{}.",
                            capture_names[p[0].value_id as usize],
                        ),
                    ));
                }

                // Build a predicate for each of the known predicate function names.
                let operator_name = string_values[p[0].value_id as usize];
                match operator_name {
                    "eq?" | "not-eq?" | "any-eq?" | "any-not-eq?" => {
                        if p.len() != 3 {
                            return Err(predicate_error(
                                row,
                                format!(
                                    "Wrong number of arguments to #eq? predicate. Expected 2, got {}.",
                                    p.len() - 1
                                ),
                            ));
                        }
                        if p[1].type_ != TYPE_CAPTURE {
                            return Err(predicate_error(
                                row,
                                format!(
                                    "First argument to #eq? predicate must be a capture name. Got literal \"{}\".",
                                    string_values[p[1].value_id as usize],
                                ),
                            ));
                        }

                        let is_positive = operator_name == "eq?" || operator_name == "any-eq?";
                        let match_all_nodes = match operator_name {
                            "eq?" | "not-eq?" => true,
                            "any-eq?" | "any-not-eq?" => false,
                            _ => unreachable!(),
                        };
                        let p1 = super::indexed::CaptureId::new(p[1].value_id);
                        text_predicates_vec.push(if p[2].type_ == TYPE_CAPTURE {
                            let p2 = super::indexed::CaptureId::new(p[2].value_id);
                            TextPredicateCapture::EqCapture(p1, p2, is_positive, match_all_nodes)
                        } else {
                            let p2 = string_values[p[2].value_id as usize].to_string().into();
                            TextPredicateCapture::EqString(p1, p2, is_positive, match_all_nodes)
                        });
                    }
                    "match?" | "not-match?" | "any-match?" | "any-not-match?" => {
                        if p.len() != 3 {
                            return Err(predicate_error(
                                row,
                                format!(
                                    "Wrong number of arguments to #match? predicate. Expected 2, got {}.",
                                    p.len() - 1
                                ),
                            ));
                        }
                        if p[1].type_ != TYPE_CAPTURE {
                            return Err(predicate_error(
                                row,
                                format!(
                                    "First argument to #match? predicate must be a capture name. Got literal \"{}\".",
                                    string_values[p[1].value_id as usize],
                                ),
                            ));
                        }
                        if p[2].type_ == TYPE_CAPTURE {
                            return Err(predicate_error(
                                row,
                                format!(
                                    "Second argument to #match? predicate must be a literal. Got capture @{}.",
                                    capture_names[p[2].value_id as usize],
                                ),
                            ));
                        }

                        let is_positive =
                            operator_name == "match?" || operator_name == "any-match?";
                        let match_all = match operator_name {
                            "match?" | "not-match?" => true,
                            "any-match?" | "any-not-match?" => false,
                            _ => unreachable!(),
                        };
                        let regex = &string_values[p[2].value_id as usize];
                        let p1 = super::indexed::CaptureId::new(p[1].value_id);
                        text_predicates_vec.push(TextPredicateCapture::MatchString(
                            p1,
                            regex::bytes::Regex::new(regex).map_err(|_| {
                                predicate_error(row, format!("Invalid regex '{regex}'"))
                            })?,
                            is_positive,
                            match_all,
                        ));
                    }

                    "set!" => property_settings_vec.push(crate::helpers::parse_property(
                        row,
                        operator_name,
                        &capture_names,
                        &string_values,
                        &p[1..],
                    )?),

                    "is?" | "is-not?" => property_predicates_vec.push((
                        crate::helpers::parse_property(
                            row,
                            operator_name,
                            &capture_names,
                            &string_values,
                            &p[1..],
                        )?,
                        operator_name == "is?",
                    )),

                    "any-of?" | "not-any-of?" => {
                        if p.len() < 2 {
                            return Err(predicate_error(
                                row,
                                format!(
                                    "Wrong number of arguments to #any-of? predicate. Expected at least 1, got {}.",
                                    p.len() - 1
                                ),
                            ));
                        }
                        if p[1].type_ != TYPE_CAPTURE {
                            return Err(predicate_error(
                                row,
                                format!(
                                    "First argument to #any-of? predicate must be a capture name. Got literal \"{}\".",
                                    string_values[p[1].value_id as usize],
                                ),
                            ));
                        }

                        let is_positive = operator_name == "any-of?";
                        let mut values = Vec::new();
                        for arg in &p[2..] {
                            if arg.type_ == TYPE_CAPTURE {
                                return Err(predicate_error(
                                    row,
                                    format!(
                                        "Arguments to #any-of? predicate must be literals. Got capture @{}.",
                                        capture_names[arg.value_id as usize],
                                    ),
                                ));
                            }
                            values.push(
                                string_values[arg.value_id as usize]
                                    .to_string()
                                    .into_boxed_str(),
                            );
                        }
                        let p1 = super::indexed::CaptureId::new(p[1].value_id);
                        text_predicates_vec.push(TextPredicateCapture::AnyString(
                            p1,
                            values.into_boxed_slice(),
                            is_positive,
                        ));
                    }

                    _ => other_predicates_vec.push(crate::predicate::QueryPredicate {
                        operator: operator_name.to_string().into(),
                        args: p[1..]
                            .iter()
                            .map(|a| {
                                if a.type_ == TYPE_CAPTURE {
                                    crate::predicate::QueryPredicateArg::Capture(a.value_id)
                                } else {
                                    crate::predicate::QueryPredicateArg::String(
                                        string_values[a.value_id as usize].to_string().into(),
                                    )
                                }
                            })
                            .collect(),
                    }),
                }
            }
        }

        let text_predicates = text_predicates_vec.build();
        let other_predicates = other_predicates_vec.acc_build();
        let property_predicates = property_predicates_vec.build();
        let property_settings = property_settings_vec.build();
        let capture_names = capture_names
            .into_iter()
            .map(|x| x.to_string().into_boxed_str())
            .collect();
        // .fold(Vec::<std::rc::Rc<str>>::new(), |mut acc, n| {
        //     if let Some(n) = acc.iter().find(|p| p.as_ref() == n) {
        //         acc.push(n.clone());
        //     } else {
        //         acc.push(n.into());
        //     }
        //     acc
        // });
        drop(ptr);
        Ok(CorePredicatesBuilder {
            source,
            capture_names,
            capture_quantifiers_vec,
            text_predicates,
            property_predicates,
            property_settings,
            other_predicates,
            rows,
        })
    }

    /// Extracts the immediate predicates (`#EQ?`, `#NOT-EQ?`, `#MATCH?`) from
    /// `self.other_predicates`, attaching each to the step it applies to.
    fn compute_immediate_predicates(
        &mut self,
        patterns: &indexed::Patterns,
        step_offsets: &[StepOffset],
    ) -> Result<ImmediatePredicates, QueryError> {
        let mut result = ImmediatePredicates {
            predicates: vec![],
            steps: vec![],
        };

        // Patterns are processed in order: the recorded calls are indexed by
        // pattern through `self.other_predicates`
        for (i, (predicates, row)) in self.other_predicates.iter_mut().zip(&self.rows).enumerate() {
            crate::immediate_preds::extract(
                i,
                self.source,
                patterns,
                step_offsets,
                predicates,
                *row,
                &mut result,
            )?;
        }
        Ok(result)
    }

    /// Consumes the builder and returns the [`CorePredicates`].
    fn build(self) -> CorePredicates {
        CorePredicates {
            capture_names: self.capture_names,
            capture_quantifiers_vec: self.capture_quantifiers_vec,
            text_predicates: self.text_predicates,
            property_predicates: self.property_predicates,
            property_settings: self.property_settings,
            general_predicates: GeneralPredicates::from_vec(self.other_predicates),
        }
    }
}

fn structure_error(message: &str) -> QueryError {
    QueryError {
        row: 0,
        column: 0,
        offset: 0,
        message: message.into(),
        kind: QueryErrorKind::Structure,
    }
}

/// Checks the parts handed to [`Query::from_parts`] for internal consistency
/// before assembling a [`Query`]: sizes, indexed ranges, and the ordering
/// invariants of `pattern_map` that the matcher relies on.
///
/// Returns a [`QueryErrorKind::Structure`] error instead of panicking further
/// down (e.g. in `EnabledPatternMap::new`), so a hostile query compiler gets a
/// diagnostic instead of a crash.
fn validate_parts(
    core: &CoreQuery,
    preds: &CorePredicates,
    imms: &ImmediatePredicates,
) -> Result<(), QueryError> {
    let bad = |msg: &str| Err(structure_error(msg));

    let n_patterns = core.patterns.len();
    let n_captures = preds.capture_names.len();

    // `step_offsets` maps source positions to steps for the immediate-predicate
    // scanner; it is *not* one entry per pattern (skip targets get none, hence
    // the extra entries in the reference output above). Only bounds and order
    // are meaningful: entries come in step order, one per step at most.
    let mut prev_step = None;
    for (i, o) in core.step_offsets.iter().enumerate() {
        if !core.steps.contains(o.step_index) {
            return bad(&format!(
                "step_offsets[{i}] points at step {} out of bounds",
                o.step_index
            ));
        }
        if let Some(prev) = prev_step
            && o.step_index.0 <= prev
        {
            return bad(&format!(
                "step_offsets are not in step order at entry {i}: {} then {}",
                prev, o.step_index.0
            ));
        }
        prev_step = Some(o.step_index.0);
    }
    if preds.capture_quantifiers_vec.len() != n_patterns {
        return bad(&format!(
            "capture_quantifiers_vec has {} rows for {n_patterns} patterns",
            preds.capture_quantifiers_vec.len()
        ));
    }
    for (what, len) in [
        ("text_predicates", preds.text_predicates.len()),
        ("property_predicates", preds.property_predicates.len()),
        ("property_settings", preds.property_settings.len()),
        ("general_predicates", preds.general_predicates.len()),
    ] {
        if len != n_patterns {
            return bad(&format!(
                "{what} has {len} entries for {n_patterns} patterns"
            ));
        }
    }
    for (i, row) in preds.capture_quantifiers_vec.iter().enumerate() {
        if row.len() != n_captures {
            return bad(&format!(
                "capture_quantifiers_vec[{i}] has {} entries for {n_captures} captures",
                row.len()
            ));
        }
    }

    // Every map entry must point at a non-empty part of the steps array, at a
    // step that actually matches (not a done marker), for a real pattern.
    for (i, e) in core.pattern_map.iter().enumerate() {
        if !core.steps.contains(e.step_index) {
            return bad(&format!(
                "pattern_map[{i}] points at step {} out of bounds",
                e.step_index
            ));
        }
        if core.steps[e.step_index].done() {
            return bad(&format!(
                "pattern_map[{i}] points at a done step (empty pattern)"
            ));
        }
        if e.pattern_index.is_none() || e.pattern_index.to_usize() >= n_patterns {
            return bad(&format!(
                "pattern_map[{i}] points at pattern {} out of bounds",
                e.pattern_index
            ));
        }
    }

    // Every pattern's step range must be inside the steps array and non-empty
    // (`EnabledPatternMap::new` asserts on an empty one).
    for i in 0..n_patterns {
        let p = &core.patterns[PatternId::new(i)];
        if !core.steps.contains_slice(&p.steps) {
            return bad(&format!("pattern {i} steps {:?} out of bounds", p.steps));
        }
        if p.steps.length.0 == 0 {
            return bad(&format!("pattern {i} has an empty step range"));
        }
    }

    // Every non-empty pattern must have an entry in the pattern map
    // (`EnabledPatternMap::new` panics otherwise).
    for i in 0..n_patterns {
        let p = &core.patterns[PatternId::new(i)];
        if p.is_empty() {
            continue;
        }
        if !core
            .pattern_map
            .iter()
            .any(|e| e.pattern_index.to_usize() == i)
        {
            return bad(&format!("pattern {i} has no entry in pattern_map"));
        }
    }

    // Immediate predicates must target a real step and a real predicate.
    for (s, i) in &imms.steps {
        if !core.steps.contains(*s) {
            return bad(&format!(
                "immediate predicate attached to step {} out of bounds",
                s
            ));
        }
        if *i >= imms.predicates.len() {
            return bad(&format!(
                "immediate predicate {i} out of the {} predicates",
                imms.predicates.len()
            ));
        }
    }

    // Capture ids referenced by steps must exist (the third slot of
    // `capture_ids` holds the immediate predicate index, so only the
    // `capture_ids()` run of actual captures is checked).
    for (sid, s) in core.steps.iter().enumerate() {
        for c in s.capture_ids() {
            if c.to_usize() >= n_captures {
                return bad(&format!(
                    "step {sid} references capture {} but there are {n_captures} captures",
                    c
                ));
            }
        }
    }

    // The pattern map must be ordered as the matcher expects: wildcard-rooted
    // patterns first, then the others sorted by root symbol.
    let wild = core.wildcard_root_pattern_count.to_usize();
    if wild > core.pattern_map.len() {
        return bad(&format!(
            "wildcard_root_pattern_count {wild} > {} pattern_map entries",
            core.pattern_map.len()
        ));
    }
    for (i, e) in core.pattern_map.iter().enumerate() {
        let is_wild = core.steps[e.step_index].symbol == crate::Symbol::WILDCARD_SYMBOL;
        if is_wild != (i < wild) {
            return bad(&format!(
                "pattern_map[{i}] wildcard-rooted: {is_wild}, but wildcard_root_pattern_count is {wild}"
            ));
        }
    }
    let mut prev = 0;
    for e in core.pattern_map.iter().skip(wild) {
        let sym = core.steps[e.step_index].symbol.to_u16();
        if sym < prev {
            return bad("pattern_map is not sorted by root symbol after the wildcard prefix");
        }
        prev = sym;
    }

    Ok(())
}

impl Query {
    /// Compiles `source`, which may contain several patterns, for `language`.
    ///
    /// Patterns are numbered ([`PatternId`]) in the order they appear in `source`.
    /// Fails with a [`QueryError`] on syntax errors, unknown node types, fields or
    /// captures, invalid predicates (wrong arity, invalid regex, ...) and patterns
    /// that can never match.
    ///
    /// ```
    /// use tsq_runner::{Query, QueryErrorKind};
    ///
    /// let q = Query::new("(identifier) @a (string_literal) @b", tree_sitter_java::language()).unwrap();
    /// assert_eq!(q.pattern_count(), 2);
    ///
    /// let err = Query::new("(not_a_node)", tree_sitter_java::language()).err().unwrap();
    /// assert_eq!(err.kind, QueryErrorKind::NodeType);
    /// ```
    pub fn new(source: &str, language: Language) -> Result<Self, QueryError> {
        let (core, core_predicates, immediate_predicates) = compile_source_parts(source, language)?;
        Query::from_parts_impl(core, core_predicates, immediate_predicates)
    }

    /// Assembles a [`Query`] out of pre-compiled parts, without going through
    /// tree-sitter's own query compiler at all.
    ///
    /// A *different* query compiler can produce the three part structs directly
    /// — [`CoreQuery`] (the steps, pattern map, patterns and offsets, plus the
    /// grammar as an owned [`crate::Language`] reference), [`CorePredicates`]
    /// (capture names/quantifiers and the per-pattern predicate lists), and
    /// [`ImmediatePredicates`] (the `#EQ?`-style predicates attached to their
    /// steps) — and hand them here.
    ///
    /// The parts are validated for internal consistency before being
    /// assembled; a malformed set of parts fails with a
    /// [`QueryErrorKind::Structure`] error instead of panicking deeper down.
    ///
    /// Only available with the `from_parts` feature, together with the part
    /// types.
    #[cfg(feature = "from_parts")]
    pub fn from_parts(
        core: CoreQuery,
        core_predicates: CorePredicates,
        immediate_predicates: ImmediatePredicates,
    ) -> Result<Query, QueryError> {
        Self::from_parts_impl(core, core_predicates, immediate_predicates)
    }

    /// Shared implementation of [`Query::new`] and [`Query::from_parts`]:
    /// validation, then assembly.
    ///
    /// [`CoreQuery`] implements [`Drop`] (it owns the language reference), so
    /// its fields are read out of a `ManuallyDrop` wrapper instead of being
    /// destructured; `CorePredicates` and `ImmediatePredicates` are plain data
    /// and are destructured by value.
    fn from_parts_impl(
        core: CoreQuery,
        core_predicates: CorePredicates,
        immediate_predicates: ImmediatePredicates,
    ) -> Result<Query, QueryError> {
        validate_parts(&core, &core_predicates, &immediate_predicates)?;

        let CoreQuery {
            mut steps,
            pattern_map,
            patterns,
            step_offsets,
            negated_fields,
            language,
            wildcard_root_pattern_count,
        } = core;

        let ImmediatePredicates {
            predicates: immediate_predicates,
            steps: immediate_pred_steps,
        } = immediate_predicates;

        let CorePredicates {
            capture_names,
            capture_quantifiers_vec,
            text_predicates,
            property_predicates,
            property_settings,
            general_predicates,
        } = core_predicates;

        let enabled_pattern_map = indexed::EnabledPatternMap::new(&patterns, &pattern_map);
        for (s, i) in immediate_pred_steps {
            steps.set_immediate_pred(s, i as u32);
        }
        let query = Query {
            steps,
            pattern_map,
            patterns,
            step_offsets,
            negated_fields,
            language: language.into_raw(),
            wildcard_root_pattern_count,
            capture_names,
            capture_quantifiers_vec,
            text_predicates,
            general_predicates,
            property_predicates,
            property_settings,
            immediate_predicates,
            precomputed_patterns: Default::default(),
            used_precomputed: Default::default(),
            enabled_pattern_map,
        };
        log::info!("\n{}", query);
        query
            .check_invariants()
            .map_err(|msg| structure_error(&msg))?;
        Ok(query)
    }

    /// Builds a single query out of several sources, one after the other.
    ///
    /// Captures with the same name are shared across sources.
    ///
    /// The main goal of this constructor is to circumvent limitations in
    /// the tree-sitter query compiler, that we use internally.
    /// For example steps are limited to 2^16, in itself by default we have similar limits,
    /// but if you get close to those limits you might get difficult to debug issues.
    /// This implementation have more checks in place to avoid silent overflow.
    ///
    /// WIP: only partially supported. Merging sources that use precomputed
    /// patterns hits a `todo!()`.
    pub fn big(
        source: impl Iterator<Item = impl AsRef<str>>,
        language: Language,
    ) -> Result<Self, QueryError> {
        let mut core = CoreQuery::empty(language.clone());
        let mut core_predicates = CorePredicates::empty();
        let mut immediate_predicates = ImmediatePredicates {
            predicates: vec![],
            steps: vec![],
        };
        let mut byte_offset = 0;

        let sources: Vec<String> = source.map(|s| s.as_ref().to_owned()).collect();
        for ((mut cor, mut cor_predicates, immediate_preds), source) in
            compile_sources_parallel(&sources, &language)?
                .into_iter()
                .zip(&sources)
        {
            let source = source.as_str();
            validate_parts(&cor, &cor_predicates, &immediate_preds)?;

            let step_offset = core.steps.count();
            let mut capture_map = vec![];
            for c in cor_predicates.capture_names {
                if let Some(i) = core_predicates
                    .capture_names
                    .iter()
                    .position(|x| x.as_ref() == c.as_ref())
                {
                    capture_map.push(CaptureId::new(num::cast(i).unwrap()));
                } else {
                    capture_map.push(CaptureId::new(
                        num::cast(core_predicates.capture_names.len()).unwrap(),
                    ));
                    // A new capture adds a column to every quantifier row
                    // accumulated so far: the patterns of the previous chunks
                    // do not capture it.
                    for row in core_predicates.capture_quantifiers_vec.iter_mut() {
                        row.push(CaptureQuantifier::Zero);
                    }
                    core_predicates.capture_names.push(c);
                }
            }
            let neg_map = core.negated_fields.extend(cor.negated_fields);
            for s in cor.steps.iter_mut() {
                s.remap_captures(&capture_map);
            }
            for s in cor.steps.iter_mut() {
                s.remap_negative_fields(&neg_map);
            }

            immediate_predicates.extend(immediate_preds, step_offset);

            core.steps.extend(cor.steps);
            for quant in cor_predicates.capture_quantifiers_vec {
                let mut q = vec![CaptureQuantifier::Zero; core_predicates.capture_names.len()];
                for (i, quant) in quant.into_iter().enumerate() {
                    q[capture_map[i].0 as usize] = quant;
                }
                core_predicates.capture_quantifiers_vec.push(q);
            }
            let pat_offset = core.patterns.len();
            core.patterns
                .extend(cor.patterns, step_offset, num::cast(byte_offset).unwrap());

            {
                for (i, mut p) in cor.pattern_map.into_enumerate() {
                    if p.precomputed != 0 {
                        todo!()
                    }
                    p.pattern_index =
                        PatternId::new(p.pattern_index.to_usize() + pat_offset.to_usize());
                    p.step_index += step_offset;
                    if i < cor.wildcard_root_pattern_count {
                        core.pattern_map
                            .insert(i + core.wildcard_root_pattern_count, p);
                    } else {
                        core.pattern_map.push(p);
                    }
                }
            }

            for mut o in cor.step_offsets {
                o.byte_offset += byte_offset.to_u32().unwrap();
                o.step_index.add_assign(step_offset);
                core.step_offsets.push(o);
            }

            core.wildcard_root_pattern_count += cor.wildcard_root_pattern_count;

            for p in cor_predicates.text_predicates.iter_mut() {
                for p in p {
                    p.remap(&capture_map);
                }
            }
            core_predicates
                .text_predicates
                .extend(cor_predicates.text_predicates);
            cor_predicates.property_predicates.check_empty();
            core_predicates
                .property_predicates
                .extend(cor_predicates.property_predicates);
            cor_predicates.general_predicates.check_empty();
            core_predicates
                .general_predicates
                .extend(cor_predicates.general_predicates);
            cor_predicates.property_settings.check_empty();
            core_predicates
                .property_settings
                .extend(cor_predicates.property_settings);

            byte_offset += source.len();
        }
        // `Query::new` keeps `pattern_map` in the order required by
        // `pattern_map_search`'s binary search (root symbol ascending, wildcard
        // rooted patterns first). Concatenating compiled chunks breaks that
        // order, so restore it now that all the steps are merged.
        core.pattern_map.sort_by_root_symbol(&core.steps);
        core.wildcard_root_pattern_count = MappedPatternId(
            core.pattern_map
                .iter()
                .take_while(|e| core.steps[e.step_index].symbol == crate::Symbol::WILDCARD_SYMBOL)
                .count() as u16,
        );

        Query::from_parts_impl(core, core_predicates, immediate_predicates)
    }
}

/// The three part structs a [`Query`] is built from, see [`Query::from_parts`].
///
/// Produced by [`compile_source_parts`], merged by [`Query::big`].
type QueryParts = (CoreQuery, CorePredicates, ImmediatePredicates);

/// Compiles one source into its three parts — [`CoreQuery`], [`CorePredicates`]
/// and [`ImmediatePredicates`] — without assembling a whole [`Query`].
///
/// This is the shared per-source compile of [`Query::new`] and of
/// [`Query::big`]'s parallel workers.
fn compile_source_parts(source: &str, language: Language) -> Result<QueryParts, QueryError> {
    let ptr: *mut ffi::TSQuery = crate::helpers::init_tsquery(source, language)?;
    let query: *mut super::ffi_extra::TSQuery = ptr.cast();
    // SAFETY: `ptr` is a valid `TSQuery` returned by `init_tsquery` (see the
    // layout checks in `ffi_extra`). It stays alive until the predicates are
    // built: `TSQueryDrop` frees it with `ts_query_delete` on drop afterwards.
    let core = unsafe { CoreQuery::from_raw(query) };

    let mut builder = CorePredicatesBuilder::new(TSQueryDrop(ptr), source)?;
    let immediate_predicates =
        builder.compute_immediate_predicates(&core.patterns, &core.step_offsets)?;
    let core_predicates = builder.build();
    Ok((core, core_predicates, immediate_predicates))
}

/// Compiles every source to its three parts in parallel, bounded by the number
/// of available cores, and returns the parts in source order.
///
/// This is safe because tree-sitter's query compiler has no global state (all
/// compilation state lives in the per-query allocation being built) and, for
/// the static grammars used here, `ts_language_copy` is a no-op returning the
/// same pointer, so sharing the `Language` across threads is free. The parts
/// themselves are single-owner values moved wholesale back to the caller (see
/// the `Send` impls on [`CorePredicates`]; the other two part types are plain
/// data and derive `Send` on their own).
///
/// `sources` is usually a flat slice, so according to the number of cores the
/// chunks are compiled in batches of up to `available_parallelism` workers; the
/// last batch may be smaller. Results are stored back into the caller-provided
/// slots in order, so the merge in [`Query::big`] stays sequential.
fn compile_sources_parallel(
    sources: &[String],
    language: &Language,
) -> Result<Vec<QueryParts>, QueryError> {
    let workers = std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(1)
        .min(sources.len())
        .max(1);
    if workers == 1 {
        return sources
            .iter()
            .map(|s| compile_source_parts(s.as_str(), language.clone()))
            .collect();
    }
    let mut out: Vec<Option<Result<QueryParts, QueryError>>> =
        sources.iter().map(|_| None).collect();
    std::thread::scope(|scope| {
        for (start, chunk) in sources.chunks(workers).enumerate() {
            let handles: Vec<_> = chunk
                .iter()
                .enumerate()
                .map(|(j, source)| {
                    let language = language.clone();
                    let i = start * workers + j;
                    scope.spawn(move || (i, compile_source_parts(source, language)))
                })
                .collect();
            for handle in handles {
                let (i, res) = handle.join().expect("compilation worker panicked");
                out[i] = Some(res);
            }
        }
    });
    out.into_iter()
        .map(|r| r.unwrap())
        .collect::<Result<Vec<_>, _>>()
}

impl Query {
    /// Quantifier of capture `cid` inside pattern `pid`.
    pub fn quant(&self, pid: PatternId, cid: CaptureId) -> CaptureQuantifier {
        self.capture_quantifiers_vec[pid.to_usize()][cid.to_usize()]
    }

    /// Patterns in which capture `cid` is guaranteed to be present
    /// (quantifier `One` or `OneOrMore`).
    pub fn quants(&self, cid: CaptureId) -> impl Iterator<Item = PatternId> {
        self.capture_quantifiers_vec
            .iter()
            .enumerate()
            .filter_map(move |(i, c)| {
                matches!(
                    c[cid.to_usize()],
                    CaptureQuantifier::One | CaptureQuantifier::OneOrMore
                )
                .then_some(PatternId::new(i))
            })
    }

    /// Total number of patterns, including disabled ones.
    pub fn pattern_count(&self) -> usize {
        self.patterns.len()
    }

    /// Position of each pattern in the pattern map, `u16::MAX` meaning disabled,
    /// indexed by [`PatternId`] (offset).
    pub fn enabled_pattern_map(&self) -> &EnabledPatternMap {
        &self.enabled_pattern_map
    }

    /// Number of patterns that are not disabled, see [`Query::disable_pattern`]
    /// and [`Query::with_one_pattern_enabled`].
    pub fn enabled_pattern_count(&self) -> usize {
        self.enabled_pattern_map.count().0 as usize
    }

    /// Number of enabled patterns whose root is a wildcard (e.g. `(_)`).
    ///
    /// Those patterns can start on any node, they are kept first in the pattern map.
    /// It is always `<= enabled_pattern_count()`.
    pub fn wildcard_root_pattern_count(&self) -> usize {
        self.wildcard_root_pattern_count.0 as usize
    }

    /// Rank of `pid` among the enabled patterns, `None` if it is disabled.
    ///
    /// Disabling a pattern shifts the rank of all the enabled patterns after it.
    ///
    /// Can be used as a dense index into an array of bits or counters:
    /// ```ignore
    /// let i = q.enabled_pattern_index(m.pattern_index).unwrap();
    /// counters[i] += 1;
    /// ```
    ///
    /// Note: without considering disabled patterns, the pattern id could be used,
    /// but predicates at the top of the query create empty patterns, so it would not be dense.
    pub fn enabled_pattern_index(&self, pid: PatternId) -> Option<MappedPatternId> {
        let i = self.enabled_pattern_map[pid];
        if i.present() {
            debug_assert!(self.pattern_map[i].pattern_index == pid);
            Some(i)
        } else {
            None
        }
    }

    /// Start byte, in the query source, of each enabled pattern (in pattern order).
    pub fn get_each_pat_start_byte(&self) -> Vec<usize> {
        let mut r = vec![];
        for (i, j) in self.enabled_pattern_map.iter().enumerate() {
            if j.present() {
                r.push(self.patterns[PatternId::new(i)].start_byte as usize);
            }
        }
        r
    }

    /// Index of the capture called `name` (without the leading `@`), if any.
    pub fn capture_index_for_name(&self, name: &str) -> Option<CaptureId> {
        self.capture_names
            .iter()
            .position(|x| x.as_ref() == name)
            .map(|i| CaptureId::new(i as u32))
    }

    /// Quantifiers of all the captures of the pattern number `index`.
    pub fn capture_quantifiers(
        &self,
        index: usize,
    ) -> impl std::ops::Index<usize, Output = CaptureQuantifier> {
        if usize::MAX == index {
            return vec![];
        }
        self.capture_quantifiers_vec[index].clone()
    }

    /// Name of capture `i` (without the leading `@`).
    pub fn capture_name(&self, i: CaptureId) -> &str {
        self.capture_names[i.to_usize()].as_ref()
    }
}

impl Query {
    /// Checks the invariants tying together `pattern_map`, `enabled_pattern_map`
    /// and `wildcard_root_pattern_count`:
    ///
    /// - `enabled_pattern_map` has one slot per pattern, `u16::MAX` meaning disabled,
    ///   the other slots are the *position* of the pattern in `pattern_map`;
    /// - `pattern_map` contains exactly the enabled patterns, each once, none of them empty;
    /// - [`EnabledPatternMap::count`] is the number of enabled patterns;
    /// - the first `wildcard_root_pattern_count` entries of `pattern_map` are exactly the
    ///   wildcard rooted patterns.
    pub(crate) fn check_invariants(&self) -> Result<(), String> {
        let is_wild =
            |e: &PatternEntry| self.steps[e.step_index].symbol == crate::Symbol::WILDCARD_SYMBOL;
        let enabled = self.enabled_pattern_map.count();
        if self.enabled_pattern_map.len() != self.patterns.len() {
            return Err(format!(
                "enabled_pattern_map has {} slots for {} patterns",
                self.enabled_pattern_map.len(),
                self.patterns.len()
            ));
        }
        let n_enabled_slots = (self.enabled_pattern_map.iter())
            .filter(|m| m.present())
            .count();
        if n_enabled_slots != enabled.0 as usize {
            return Err(format!(
                "enabled_pattern_count is {enabled:?} but {n_enabled_slots} patterns are enabled"
            ));
        }
        if self.pattern_map.count() != enabled {
            return Err(format!(
                "pattern_map has {} entries for {enabled:?} enabled patterns",
                self.pattern_map.len()
            ));
        }
        for (pid, m) in self.enabled_pattern_map.iter().enumerate() {
            if !m.present() {
                continue;
            }
            match self.pattern_map.get(*m) {
                Some(e) if e.pattern_index.to_usize() == pid => (),
                Some(e) => {
                    return Err(format!(
                        "enabled_pattern_map[{pid}] = {m:?} but pattern_map[{m:?}] is pattern {}",
                        e.pattern_index.to_usize()
                    ));
                }
                None => {
                    return Err(format!(
                        "enabled_pattern_map[{pid}] = {m:?} is out of pattern_map"
                    ));
                }
            }
        }
        for (i, e) in self.pattern_map.iter().enumerate() {
            if self.steps[e.step_index].done() {
                return Err(format!("pattern_map[{i}] is an empty pattern"));
            }
        }
        let wild = self.wildcard_root_pattern_count;
        if wild > enabled {
            return Err(format!(
                "wildcard_root_pattern_count {wild:?} > enabled_pattern_count {enabled:?}"
            ));
        }
        for (i, e) in self.pattern_map.enumerate() {
            if is_wild(e) != (i < wild) {
                return Err(format!(
                    "pattern_map[{i:?}] wildcard rooted: {}, but wildcard_root_pattern_count is {wild:?}",
                    is_wild(e)
                ));
            }
        }
        Ok(())
    }

    /// Disables a pattern, it won't match anymore.
    ///
    /// The pattern still counts in [`Query::pattern_count`] and keeps its [`PatternId`],
    /// but it is removed from [`Query::enabled_pattern_count`],
    /// [`Query::wildcard_root_pattern_count`] (if it was wildcard rooted) and the
    /// enabled indexes ([`Query::enabled_pattern_index`]) of the following patterns shift.
    /// Disabling an already disabled pattern is a no-op.
    pub fn disable_pattern(&mut self, pattern_index: PatternId) {
        for (i, pattern) in self.pattern_map.enumerate() {
            if pattern.pattern_index == pattern_index && i < self.wildcard_root_pattern_count {
                self.wildcard_root_pattern_count.dec();
                break;
            }
        }
        self.enabled_pattern_map.disable(pattern_index);
        // Remove the given pattern from the pattern map. Its steps will still
        // be in the `steps` array, but they will never be read.
        self.pattern_map
            .retain(|pattern| pattern.pattern_index != pattern_index)
        // TODO check if the quantifier vec should also be updated
    }

    /// Disables every pattern but one, equivalent to calling [`Query::disable_pattern`]
    /// on all the others.
    ///
    /// You can call [`Query::enabled_pattern_index`] to get the index of a pattern in the enabled pattern map.
    ///
    /// # Surprising index
    ///
    /// `i` is **not** a [`PatternId`] (the order of the patterns in the query source).
    /// It is a position in the query's internal pattern table, where patterns whose root
    /// is a wildcard (`(_)`, see [`Query::wildcard_root_pattern_count`]) come *first*,
    /// followed by the other patterns.
    #[allow(clippy::result_large_err)]
    #[deprecated = "use `only_one_pattern_enabled` instead"]
    pub fn with_one_pattern_enabled(mut self, i: MappedPatternId) -> Result<Self, Self> {
        if !i.present()
            || self.enabled_pattern_count() == 0
            || self.enabled_pattern_count() <= i.0 as usize
        {
            return Err(self);
        }
        self.wildcard_root_pattern_count = if i < self.wildcard_root_pattern_count {
            MappedPatternId(1)
        } else {
            MappedPatternId(0)
        };
        let pattern = self.pattern_map.remove(i.0 as usize);
        self.enabled_pattern_map
            .set_only_one_enabled(pattern.pattern_index);
        self.pattern_map = indexed::PatternMap::new(pattern);
        Ok(self)
    }

    #[inline]
    #[allow(clippy::result_large_err)]
    /// Disables every pattern but one, equivalent to calling [`Query::disable_pattern`]
    /// on all the others.
    ///
    /// `i` is the index of the pattern in the order it appears in the query.
    ///
    /// return Err(self) if `i` is out of bounds or was already disabled.
    pub fn only_one_pattern_enabled(self, i: usize) -> Result<Self, Self> {
        let x = self
            .enabled_pattern_map
            .iter()
            .filter(|x| x.present())
            .nth(i);
        if let Some(&x) = x {
            #[expect(deprecated)]
            self.with_one_pattern_enabled(x)
        } else {
            Err(self)
        }
    }
}

impl Query {
    pub(super) fn field_name(&self, field_id: ffi::TSFieldId) -> &str {
        let ptr = unsafe { ffi::ts_language_field_name_for_id(self.language, field_id) };
        if !ptr.is_null() {
            unsafe { std::ffi::CStr::from_ptr(ptr) }.to_str().unwrap()
        } else {
            ""
        }
    }

    /// Port of `ts_query__step_is_fallible` (query.c)
    pub(super) fn step_is_fallible(&self, step_index: StepId) -> bool {
        let step = &self.steps[step_index];
        // pass through steps only exist to branch, they never match a node.
        let mut next_step_index = step_index;
        let next_step = loop {
            next_step_index = next_step_index.next_step_index();
            assert!(self.steps.contains(next_step_index));
            let next_step = &self.steps[next_step_index];
            if !next_step.is_pass_through() {
                break next_step;
            }
        };
        next_step.depth != PATTERN_DONE_MARKER
            && (next_step.depth > step.depth
                || (next_step.depth == step.depth && next_step.is_immediate()))
            && (!next_step.parent_pattern_guaranteed() || step.is_wildcard())
    }

    pub(super) fn pattern_map_search(&self, needle: super::Symbol) -> Option<MappedPatternId> {
        let mut base_index = self.wildcard_root_pattern_count;
        let mut size: usize = self.pattern_map.len() - base_index.to_usize();
        if size == 0 {
            return None;
        }
        while size > 1 {
            let half_size = size / 2;
            let mid_index = base_index + half_size;
            let pattern_entry: &PatternEntry = &self.pattern_map[mid_index];
            let mid_symbol = self.steps[pattern_entry.step_index].symbol.to_usize();
            if needle.to_usize() > mid_symbol {
                base_index = mid_index
            };
            size -= half_size;
        }

        let pattern_entry: &PatternEntry = &self.pattern_map[base_index];
        let mut symbol = self.steps[pattern_entry.step_index].symbol.to_usize();

        if needle.to_usize() > symbol {
            base_index.inc();
            if base_index < self.pattern_map.count() {
                let pattern_entry: &PatternEntry = &self.pattern_map[base_index];
                symbol = self.steps[pattern_entry.step_index].symbol.to_usize();
            }
        }

        if needle.to_usize() == symbol {
            Some(base_index)
        } else {
            None
        }
    }

    pub(crate) fn text_predicates_for_pattern_id(
        &self,
        pattern_index: indexed::PatternId,
    ) -> impl Iterator<Item = &TextPredicateCapture> {
        self.text_predicates.preds_for_patern_id(pattern_index)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::QueryErrorKind;

    fn java() -> crate::Language {
        tree_sitter_java::language()
    }

    fn query(source: &str) -> Query {
        Query::new(source, java()).unwrap()
    }

    fn query_err(source: &str) -> QueryError {
        match Query::new(source, java()) {
            Ok(_) => panic!("expected {source:?} to fail to compile"),
            Err(e) => e,
        }
    }

    fn mpi(i: u16) -> Option<MappedPatternId> {
        Some(MappedPatternId(i))
    }

    fn text_preds(q: &Query, pattern: usize) -> Vec<&TextPredicateCapture> {
        q.text_predicates_for_pattern_id(PatternId::new(pattern))
            .collect()
    }

    const MULTI: &str =
        "(identifier) @a\n(string_literal) @b\n(class_declaration name: (identifier) @c)";

    #[test]
    fn new_reports_syntax_error_for_unbalanced_parens() {
        assert_eq!(query_err("(identifier").kind, QueryErrorKind::Syntax);
        assert_eq!(query_err("(identifier))").kind, QueryErrorKind::Syntax);
    }

    #[test]
    fn new_reports_unknown_node_type() {
        assert_eq!(
            query_err("(not_a_java_node) @x").kind,
            QueryErrorKind::NodeType
        );
    }

    #[test]
    fn new_reports_unknown_field() {
        let e = query_err("(class_declaration not_a_field: (identifier)) @x");
        assert_eq!(e.kind, QueryErrorKind::Field);
    }

    #[test]
    fn new_reports_unknown_capture_in_predicate() {
        let e = query_err(r#"((identifier) @a (#eq? @b "x"))"#);
        assert_eq!(e.kind, QueryErrorKind::Capture);
    }

    #[test]
    fn new_reports_invalid_predicate_arguments() {
        for src in [
            // wrong arity
            r#"((identifier) @a (#eq? @a))"#,
            r#"((identifier) @a (#match? @a))"#,
            r#"((identifier) @a (#any-of?))"#,
            // first argument must be a capture
            r#"((identifier) @a (#eq? "x" @a))"#,
            r#"((identifier) @a (#match? "x" "y"))"#,
            r#"((identifier) @a (#any-of? "x" "y"))"#,
            // #match? second argument must be a literal
            r#"((identifier) @a (#match? @a @a))"#,
            // #any-of? arguments must be literals
            r#"((identifier) @a (#any-of? @a @a))"#,
        ] {
            assert_eq!(query_err(src).kind, QueryErrorKind::Predicate, "{src}");
        }
    }

    #[test]
    fn new_reports_invalid_regex_in_match_predicate() {
        let e = query_err(r#"((identifier) @a (#match? @a "("))"#);
        assert_eq!(e.kind, QueryErrorKind::Predicate);
        assert!(e.message.contains("Invalid regex"), "{}", e.message);
    }

    #[test]
    fn new_reports_impossible_pattern_as_structure() {
        // a string literal can't contain an identifier
        let e = query_err("(string_literal (identifier)) @x");
        assert_eq!(e.kind, QueryErrorKind::Structure);
    }

    #[test]
    fn pattern_count_and_start_bytes_follow_pattern_order() {
        let q = query(MULTI);
        assert_eq!(q.pattern_count(), 3);
        assert_eq!(q.enabled_pattern_count(), 3);
        assert_eq!(
            q.get_each_pat_start_byte(),
            vec![
                MULTI.find("(identifier)").unwrap(),
                MULTI.find("(string_literal)").unwrap(),
                MULTI.find("(class_declaration").unwrap(),
            ]
        );
    }

    #[test]
    fn capture_names_and_indexes() {
        let q = query(
            "(identifier) @id\n(string_literal) @s\n(class_declaration name: (identifier) @id)",
        );
        assert_eq!(q.capture_names.len(), 2);
        assert_eq!(q.capture_index_for_name("id"), Some(CaptureId::new(0)));
        assert_eq!(q.capture_index_for_name("s"), Some(CaptureId::new(1)));
        assert_eq!(q.capture_index_for_name("missing"), None);
        assert_eq!(q.capture_name(CaptureId::new(0)), "id");
        assert_eq!(q.capture_name(CaptureId::new(1)), "s");
    }

    #[test]
    fn capture_quantifiers_per_pattern() {
        let q = query(
            "(identifier) @one\n(identifier)? @opt\n(identifier)* @star\n(identifier)+ @plus",
        );
        let one = q.capture_index_for_name("one").unwrap();
        let opt = q.capture_index_for_name("opt").unwrap();
        let star = q.capture_index_for_name("star").unwrap();
        let plus = q.capture_index_for_name("plus").unwrap();

        assert_eq!(q.quant(PatternId::new(0), one), CaptureQuantifier::One);
        assert_eq!(
            q.quant(PatternId::new(1), opt),
            CaptureQuantifier::ZeroOrOne
        );
        assert_eq!(
            q.quant(PatternId::new(2), star),
            CaptureQuantifier::ZeroOrMore
        );
        assert_eq!(
            q.quant(PatternId::new(3), plus),
            CaptureQuantifier::OneOrMore
        );
        // a capture that is not part of a pattern is `Zero` for that pattern
        assert_eq!(q.quant(PatternId::new(0), opt), CaptureQuantifier::Zero);
        assert_eq!(q.quant(PatternId::new(3), one), CaptureQuantifier::Zero);
        assert_eq!(
            q.capture_quantifiers(1)[opt.to_usize()],
            CaptureQuantifier::ZeroOrOne
        );

        // `quants` only yields patterns where the capture is `One` or `OneOrMore`
        assert_eq!(q.quants(one).collect::<Vec<_>>(), vec![PatternId::new(0)]);
        assert_eq!(q.quants(plus).collect::<Vec<_>>(), vec![PatternId::new(3)]);
        assert_eq!(q.quants(opt).count(), 0);
        assert_eq!(q.quants(star).count(), 0);
    }

    #[test]
    fn disable_pattern_shifts_enabled_indexes() {
        let mut q = query(MULTI);
        q.disable_pattern(PatternId::new(1));
        assert_eq!(q.enabled_pattern_count(), 2);
        assert_eq!(q.enabled_pattern_index(PatternId::new(0)), mpi(0));
        assert_eq!(q.enabled_pattern_index(PatternId::new(1)), None);
        assert_eq!(q.enabled_pattern_index(PatternId::new(2)), mpi(1));
        assert_eq!(
            q.get_each_pat_start_byte(),
            vec![
                MULTI.find("(identifier)").unwrap(),
                MULTI.find("(class_declaration").unwrap(),
            ]
        );
        // the pattern is still part of the query, only disabled
        assert_eq!(q.pattern_count(), 3);
    }

    #[test]
    fn with_one_pattern_enabled_keeps_only_that_pattern_0() {
        #[expect(deprecated)]
        let q = query(MULTI)
            .with_one_pattern_enabled(MappedPatternId(0))
            .ok()
            .unwrap();
        assert_eq!(q.enabled_pattern_count(), 1);
        assert_eq!(q.enabled_pattern_index(PatternId::new(0)), mpi(0));
        assert_eq!(q.enabled_pattern_index(PatternId::new(1)), None);
        assert_eq!(q.enabled_pattern_index(PatternId::new(2)), None);
        assert_eq!(q.get_each_pat_start_byte(), vec![0]);
    }

    #[test]
    fn with_one_pattern_enabled_keeps_only_that_pattern_1() {
        #[expect(deprecated)]
        let q = query(MULTI)
            .with_one_pattern_enabled(MappedPatternId(1))
            .ok()
            .unwrap();
        assert_eq!(q.enabled_pattern_count(), 1);
        assert_eq!(q.enabled_pattern_index(PatternId::new(0)), None);
        assert_eq!(q.enabled_pattern_index(PatternId::new(1)), mpi(0));
        assert_eq!(q.enabled_pattern_index(PatternId::new(2)), None);
        assert_eq!(q.get_each_pat_start_byte(), vec![16]);
    }

    #[test]
    fn with_one_pattern_enabled_keeps_only_that_pattern_2() {
        #[expect(deprecated)]
        let q = query(MULTI)
            .with_one_pattern_enabled(MappedPatternId(2))
            .ok()
            .unwrap();
        assert_eq!(q.enabled_pattern_count(), 1);
        assert_eq!(q.enabled_pattern_index(PatternId::new(0)), None);
        assert_eq!(q.enabled_pattern_index(PatternId::new(1)), None);
        assert_eq!(q.enabled_pattern_index(PatternId::new(2)), mpi(0));
        assert_eq!(q.get_each_pat_start_byte(), vec![36]);
    }

    const WILD: &str = "(_) @w\n(identifier) @a\n(_) @v";

    #[test]
    fn wildcard_root_pattern_count_counts_wildcard_rooted_patterns() {
        let q = query(WILD);
        assert_eq!(q.pattern_count(), 3);
        assert_eq!(q.enabled_pattern_count(), 3);
        assert_eq!(q.wildcard_root_pattern_count(), 2);
        assert_eq!(query(MULTI).wildcard_root_pattern_count(), 0);
    }

    #[test]
    fn disable_pattern_updates_wildcard_root_pattern_count_with_enabled_count() {
        // disabling a non-wildcard pattern leaves the wildcard count alone
        let mut q = query(WILD);
        q.disable_pattern(PatternId::new(1));
        assert_eq!(q.enabled_pattern_count(), 2);
        assert_eq!(q.wildcard_root_pattern_count(), 2);

        // disabling wildcard patterns decrements both
        q.disable_pattern(PatternId::new(0));
        assert_eq!(q.enabled_pattern_count(), 1);
        assert_eq!(q.wildcard_root_pattern_count(), 1);
        q.disable_pattern(PatternId::new(2));
        assert_eq!(q.enabled_pattern_count(), 0);
        assert_eq!(q.wildcard_root_pattern_count(), 0);
    }

    #[test]
    fn disable_pattern_twice_does_not_change_wildcard_root_pattern_count_again() {
        let mut q = query(WILD);
        q.disable_pattern(PatternId::new(0));
        q.disable_pattern(PatternId::new(0));
        assert_eq!(q.enabled_pattern_count(), 2);
        assert_eq!(q.wildcard_root_pattern_count(), 1);
    }

    #[test]
    fn wildcard_root_pattern_count_never_exceeds_enabled_pattern_count() {
        let mut q = query(WILD);
        for p in [1, 0, 2] {
            q.disable_pattern(PatternId::new(p));
            assert!(q.wildcard_root_pattern_count() <= q.enabled_pattern_count());
        }
    }

    #[test]
    fn with_one_pattern_enabled_wildcard_root_pattern_count() {
        // pattern_map keeps wildcard rooted patterns first, `i` indexes it
        #[expect(deprecated)]
        let q = query(WILD)
            .with_one_pattern_enabled(MappedPatternId(0))
            .ok()
            .unwrap();
        assert_eq!(q.wildcard_root_pattern_count(), 1);
        #[expect(deprecated)]
        let q = query(WILD)
            .with_one_pattern_enabled(MappedPatternId(1))
            .ok()
            .unwrap();
        assert_eq!(q.wildcard_root_pattern_count(), 1);
        #[expect(deprecated)]
        let q = query(WILD)
            .with_one_pattern_enabled(MappedPatternId(2))
            .ok()
            .unwrap();
        assert_eq!(q.wildcard_root_pattern_count(), 0);
        assert_eq!(q.enabled_pattern_index(PatternId::new(1)), mpi(0));
    }

    #[test]
    fn with_one_pattern_enabled_keeps_counts_consistent() {
        for i in 0..3 {
            #[expect(deprecated)]
            let q = query(WILD)
                .with_one_pattern_enabled(MappedPatternId(i))
                .ok()
                .unwrap();
            assert_eq!(q.enabled_pattern_count(), 1);
            assert!(q.wildcard_root_pattern_count() <= q.enabled_pattern_count());
            assert_eq!(q.pattern_count(), 3);
        }
    }

    /// `with_one_pattern_enabled(i)` must be equivalent to disabling every other pattern.
    #[test]
    fn with_one_pattern_enabled_is_equivalent_to_disabling_all_others() {
        for src in [MULTI, WILD] {
            let n = query(src).pattern_count();
            for i in 0..n as u16 {
                #[expect(deprecated)]
                let one = query(src)
                    .with_one_pattern_enabled(MappedPatternId(i))
                    .ok()
                    .unwrap();

                // `i` indexes `pattern_map`, find which pattern it designates
                let kept = query(src).pattern_map[MappedPatternId(i)].pattern_index;
                let mut many = query(src);
                for p in (0..n).map(PatternId::new).filter(|p| *p != kept) {
                    many.disable_pattern(p);
                }

                let ctx = format!("{src:?} i={i} kept={kept:?}");
                assert_eq!(
                    one.enabled_pattern_count(),
                    many.enabled_pattern_count(),
                    "{ctx}"
                );
                assert_eq!(
                    one.wildcard_root_pattern_count(),
                    many.wildcard_root_pattern_count(),
                    "{ctx}"
                );
                assert_eq!(one.pattern_count(), many.pattern_count(), "{ctx}");
                assert_eq!(
                    one.get_each_pat_start_byte(),
                    many.get_each_pat_start_byte(),
                    "{ctx}"
                );
                for p in (0..n).map(PatternId::new) {
                    assert_eq!(
                        one.enabled_pattern_index(p),
                        many.enabled_pattern_index(p),
                        "{ctx} p={p:?}"
                    );
                }
                assert_eq!(one.pattern_map.len(), many.pattern_map.len(), "{ctx}");
                for (a, b) in one.pattern_map.iter().zip(many.pattern_map.iter()) {
                    assert_eq!(a.pattern_index, b.pattern_index, "{ctx}");
                    assert_eq!(a.step_index, b.step_index, "{ctx}");
                }
            }
        }
    }

    #[test]
    #[expect(deprecated)] // TODO remove once with_one_pattern_enabled is made non-public
    fn with_one_pattern_enabled_out_of_range_is_an_error() {
        assert!(
            query(MULTI)
                .with_one_pattern_enabled(MappedPatternId(3))
                .is_err()
        );
        assert!(
            query(MULTI)
                .with_one_pattern_enabled(MappedPatternId(u16::MAX))
                .is_err()
        );
        let mut q = query(MULTI);
        q.disable_pattern(PatternId::new(0));
        // only 2 patterns remain enabled
        assert!(
            q.clone()
                .with_one_pattern_enabled(MappedPatternId(2))
                .is_err()
        );
        let q = q.with_one_pattern_enabled(MappedPatternId(1)).ok().unwrap();
        assert_eq!(q.enabled_pattern_count(), 1);
    }

    #[test]
    fn text_predicates_are_registered_per_pattern() {
        let q = query(
            "((identifier) @a (#eq? @a \"foo\"))\n\
             ((identifier) @b (#match? @b \"^x\"))\n\
             ((identifier) @c (#any-of? @c \"a\" \"b\"))\n\
             (identifier) @d",
        );
        match text_preds(&q, 0).as_slice() {
            [TextPredicateCapture::EqString(c, s, _, _)] => {
                assert_eq!(*c, CaptureId::new(0));
                assert_eq!(&**s, "foo");
            }
            other => panic!("unexpected predicates {other:?}"),
        }
        match text_preds(&q, 1).as_slice() {
            [TextPredicateCapture::MatchString(c, re, _, _)] => {
                assert_eq!(*c, CaptureId::new(1));
                assert_eq!(re.as_str(), "^x");
            }
            other => panic!("unexpected predicates {other:?}"),
        }
        match text_preds(&q, 2).as_slice() {
            [TextPredicateCapture::AnyString(c, values, _)] => {
                assert_eq!(*c, CaptureId::new(2));
                assert_eq!(values.iter().map(|v| &**v).collect::<Vec<_>>(), ["a", "b"]);
            }
            other => panic!("unexpected predicates {other:?}"),
        }
        assert!(text_preds(&q, 3).is_empty());
    }

    #[test]
    fn field_name_resolves_field_ids() {
        let q = query("(class_declaration name: (identifier) @n)");
        let name = java().field_id_for_name("name").unwrap().get();
        assert_eq!(q.field_name(name), "name");
        assert_eq!(q.field_name(0), "");
    }

    #[test]
    fn step_is_fallible_only_for_optional_later_siblings() {
        // the second identifier may be absent, so the first step can fail
        let q = query("(argument_list (identifier) @a (identifier) @b)");
        assert!(q.step_is_fallible(StepId::new(0)));
        assert!(!q.step_is_fallible(StepId::new(1)));

        // mandatory children and the last step are never fallible
        let q = query("(class_declaration name: (identifier) @n body: (class_body))");
        assert!(!q.step_is_fallible(StepId::new(0)));
        assert!(!q.step_is_fallible(StepId::new(1)));
        assert!(!q.step_is_fallible(StepId::new(2)));
    }

    #[test]
    fn pattern_map_search_finds_root_symbols_only() {
        let q = query(MULTI);
        for (i, entry) in q.pattern_map.enumerate() {
            let symbol = q.steps[entry.step_index].symbol;
            assert_eq!(q.pattern_map_search(symbol), Some(i));
        }
        let other = query("(method_declaration) @m");
        let missing = other.steps[other.pattern_map[MappedPatternId(0)].step_index].symbol;
        assert_eq!(q.pattern_map_search(missing), None);
    }

    #[test]
    fn with_precomputed_splits_precomputed_from_remaining_patterns() {
        let (precomp, rest) = Query::with_precomputed(
            "(string_literal) @b\n(class_declaration name: (identifier) @c)",
            java(),
            &["(identifier) @p"][..],
        )
        .unwrap();
        assert_eq!(precomp.enabled_pattern_count(), 1);
        assert_eq!(precomp.enabled_pattern_index(PatternId::new(0)), mpi(0));
        assert_eq!(precomp.used_precomputed, 1);

        assert_eq!(rest.enabled_pattern_count(), 2);
        assert_eq!(rest.enabled_pattern_index(PatternId::new(0)), None);
        assert_eq!(rest.enabled_pattern_index(PatternId::new(1)), mpi(0));
        assert_eq!(rest.enabled_pattern_index(PatternId::new(2)), mpi(1));
        assert_eq!(rest.used_precomputed, 0);
    }

    const INVARIANT_SOURCES: &[&str] = &[
        MULTI,
        WILD,
        "(identifier) (#EQ? \"a\")\n",
        "(_) (#EQ? \"a\")\n(identifier) (#EQ? \"a\")\n(_)\n",
        "(string_literal)\n(_)\n(identifier) (#EQ? \"a\")\n(_) (#EQ? \"b\")\n",
    ];

    #[track_caller]
    fn assert_invariants(q: &Query, ctx: &str) {
        if let Err(e) = q.check_invariants() {
            panic!("{ctx}: {e}\n{q:?}");
        }
    }

    #[test]
    fn new_satisfies_invariants() {
        for src in INVARIANT_SOURCES {
            assert_invariants(&query(src), src);
        }
    }

    #[test]
    fn disable_pattern_keeps_invariants() {
        for src in INVARIANT_SOURCES {
            let n = query(src).pattern_count();
            // every subset of disabled patterns would be overkill, try every prefix order
            for start in 0..n {
                let mut q = query(src);
                for k in 0..n {
                    q.disable_pattern(PatternId::new((start + k) % n));
                    assert_invariants(&q, &format!("{src:?} start {start} after {k}"));
                }
            }
        }
    }

    #[test]
    fn with_one_pattern_enabled_keeps_invariants() {
        for src in INVARIANT_SOURCES {
            let n = query(src).enabled_pattern_count();
            for i in 0..n as u16 {
                #[expect(deprecated)]
                let q = query(src)
                    .with_one_pattern_enabled(MappedPatternId(i))
                    .ok()
                    .unwrap();
                assert_invariants(&q, &format!("{src:?} i {i}"));
            }
        }
    }

    #[test]
    fn only_one_pattern_enabled_keeps_expected_pattern() {
        let src = "(identifier) @id (#eq? @id \"a\")\n(string_literal) @s\n(class_declaration name: (identifier) @id)";
        let q = query(src);
        assert_eq!(q.pattern_count(), 4);
        assert_eq!(q.enabled_pattern_count(), 3);
        // assert_eq!()
        let q = query(src).only_one_pattern_enabled(0).unwrap();
        assert_eq!(q.pattern_count(), 4);
        assert_eq!(q.enabled_pattern_count(), 1);

        let q = query(src).only_one_pattern_enabled(1).unwrap();
        assert_eq!(q.pattern_count(), 4);
        assert_eq!(q.enabled_pattern_count(), 1);
        assert_eq!(
            q.enabled_pattern_index(PatternId::new(2)),
            Some(MappedPatternId(0))
        );

        let q = query(src).only_one_pattern_enabled(2).unwrap();
        assert_eq!(q.pattern_count(), 4);
        assert_eq!(q.enabled_pattern_count(), 1);
        assert_eq!(
            q.enabled_pattern_index(PatternId::new(3)),
            Some(MappedPatternId(0))
        );

        let q = query(src).only_one_pattern_enabled(3).unwrap_err();
        assert_eq!(q.pattern_count(), 4);
        assert_eq!(q.enabled_pattern_count(), 3);
    }

    #[test]
    fn big_single_source_matches_new() {
        let q = Query::big(["(identifier) @a"].into_iter(), java()).unwrap();
        assert_eq!(q.pattern_count(), 1);
        assert_eq!(q.enabled_pattern_count(), 1);
        assert_eq!(q.capture_index_for_name("a"), Some(CaptureId::new(0)));
    }

    #[test]
    fn big_concatenates_patterns_and_captures() {
        let a = "(identifier) @a";
        let b = "(string_literal) @b";
        let q = Query::big([a, b].into_iter(), java()).unwrap();
        assert_eq!(q.pattern_count(), 2);
        assert_eq!(q.enabled_pattern_count(), 2);
        assert_eq!(q.capture_index_for_name("a"), Some(CaptureId::new(0)));
        assert_eq!(q.capture_index_for_name("b"), Some(CaptureId::new(1)));
        assert_eq!(q.get_each_pat_start_byte(), vec![0, a.len()]);
    }

    #[test]
    fn big_shares_capture_ids_by_name_and_remaps_predicates() {
        let q = Query::big(
            [
                "((identifier) @x (#eq? @x \"foo\"))",
                "((string_literal) @x (#match? @x \"^y\"))",
            ]
            .into_iter(),
            java(),
        )
        .unwrap();
        assert_eq!(q.capture_names.len(), 1);
        assert_eq!(
            q.quants(CaptureId::new(0)).collect::<Vec<_>>(),
            vec![PatternId::new(0), PatternId::new(1)]
        );
        assert!(matches!(
            text_preds(&q, 0).as_slice(),
            [TextPredicateCapture::EqString(c, _, _, _)] if *c == CaptureId::new(0)
        ));
        assert!(matches!(
            text_preds(&q, 1).as_slice(),
            [TextPredicateCapture::MatchString(c, _, _, _)] if *c == CaptureId::new(0)
        ));
    }

    #[test]
    fn big_remaps_negated_field_list_ids() {
        // Chunk c repeats a's negated list (`!name`): merging must reuse the
        // already-registered list instead of appending a duplicate, mirroring
        // how `ts_query__add_negated_fields` dedups within one compilation.
        let a = "(class_declaration !name) @a";
        let b = "(method_declaration !body) @b";
        let c = "(class_declaration !name) @c";
        let q = Query::big([a, b, c].into_iter(), java()).unwrap();
        let refs = [query(a), query(b), query(c)];

        // A single-field `!field` list has the same shape in every chunk
        // (`[0, <field id>, 0]`).
        for r in &refs {
            assert_eq!(r.negated_fields.0.len(), 3);
        }
        assert_eq!(refs[0].negated_fields.0, refs[2].negated_fields.0);

        // c duplicates a's list, so the merged array holds each distinct list
        // exactly once: the sentinel, `!name`, and `!body`.
        let name_field = refs[0].negated_fields.0[1];
        let body_field = refs[1].negated_fields.0[1];
        assert_ne!(name_field, body_field);
        assert_eq!(q.negated_fields.0, vec![0, name_field, 0, body_field, 0]);

        // Every step keeps resolving to its own chunk's fields: a's list sits
        // at offset 1, b's at offset 3, and c's dedups onto a's offset 1.
        let n_a_steps = refs[0].steps.0.len();
        let n_b_steps = refs[1].steps.0.len();
        for (i, s) in q.steps.0.iter().enumerate() {
            let (orig, ref_neg) = if i < n_a_steps {
                (
                    refs[0].steps.0[i].negated_field_list_id,
                    &refs[0].negated_fields,
                )
            } else if i < n_a_steps + n_b_steps {
                let j = i - n_a_steps;
                (
                    refs[1].steps.0[j].negated_field_list_id,
                    &refs[1].negated_fields,
                )
            } else {
                let j = i - n_a_steps - n_b_steps;
                (
                    refs[2].steps.0[j].negated_field_list_id,
                    &refs[2].negated_fields,
                )
            };
            let expected_id = if orig == 0 {
                0
            } else {
                let list = ref_neg.get(orig).collect::<Vec<_>>();
                list_offset(&q.negated_fields.0, &list) as u16
            };
            assert_eq!(s.negated_field_list_id, expected_id, "step {i}");
            if let Some(list_id) = s.negated_field_list_id() {
                assert_eq!(
                    q.negated_fields.get(list_id).collect::<Vec<_>>(),
                    ref_neg.get(orig).collect::<Vec<_>>(),
                    "step {i} resolves to the wrong negated fields"
                );
            }
        }
    }

    #[test]
    fn big_shares_immediate_predicates_by_value_and_attaches_steps() {
        // Chunk b repeats chunk a's `(#EQ? "foo")` predicate: merging must
        // reuse the already-registered predicate instead of appending a
        // duplicate, mirroring how `ImmediatePredicates::push` dedups within
        // one compilation.
        let a = "(identifier) @a (#EQ? \"foo\")";
        let b = "(identifier) @b (#EQ? \"foo\")\n(string_literal) @s (#EQ? \"\\\"hi\\\"\")";
        let q = Query::big([a, b].into_iter(), java()).unwrap();
        let reference = query(&format!("{a}\n{b}"));

        // Dedup across chunks: `(#EQ? "foo")` is shared, `(#EQ? "\"hi\"")`
        // is only in chunk b, exactly like `Query::new` dedups equal
        // predicates within one compilation.
        assert_eq!(q.immediate_predicates.len(), 2);
        assert_eq!(q.immediate_predicates, reference.immediate_predicates);

        // Each predicate is attached to its chunk's (shifted) steps, at the
        // same positions as in the concatenated reference: steps 0 and 3 (the
        // `(identifier)` steps of chunks a and b) carry predicate 0, step 6
        // (the `(string_literal)` step) carries predicate 1. Without the
        // attachment, no step would be flagged at all.
        let flagged = |q: &Query| {
            q.steps
                .iter()
                .enumerate()
                .filter(|(_, s)| s.has_immediate_pred())
                .map(|(i, s)| (i, s.immediate_pred().unwrap()))
                .collect::<Vec<_>>()
        };
        assert_eq!(flagged(&q), flagged(&reference));
        assert_eq!(flagged(&q), vec![(0, 0), (3, 0), (6, 1)]);
    }

    /// Returns the offset at which the zero-terminated run `list` starts in
    /// `merged`, panicking if it is absent. Scans runs the same way
    /// `NegatedFields::add_list` does during the merge.
    fn list_offset(merged: &[u16], list: &[u16]) -> usize {
        assert!(!list.is_empty());
        let mut start = 0;
        while start < merged.len() {
            let len = merged[start..].iter().take_while(|f| **f != 0).count();
            if len == list.len() && merged[start..start + len] == list[..] {
                return start;
            }
            start += len + 1; // skip the run and its terminator
        }
        panic!("list {list:?} not found in {merged:?}");
    }

    /// Mirrors the layout of a 3-pattern query (rooted, wildcard-rooted,
    /// predicate-only) and exercises `CoreQuery::from_arrays` without FFI,
    /// so the unsafe array conversions can be checked under Miri.
    #[test]
    fn core_query_from_arrays() {
        use crate::ffi_extra::{QueryPattern, TSPatternEntry, TSQueryStep, TSStepOffset};
        use crate::utils::Slice;

        let mut steps = vec![
            TSQueryStep {
                symbol: 1,
                supertype_symbol: 0,
                field: 0,
                capture_ids: [u16::MAX; 3],
                depth: 0,
                alternative_index: 0,
                negated_field_list_id: 0,
                bit_field: 0,
            },
            TSQueryStep {
                symbol: 1,
                supertype_symbol: 0,
                field: 0,
                capture_ids: [u16::MAX; 3],
                depth: PATTERN_DONE_MARKER,
                alternative_index: 0,
                negated_field_list_id: 0,
                bit_field: (1 << 7) | (1 << 8),
            },
            TSQueryStep {
                symbol: 0,
                supertype_symbol: 0,
                field: 0,
                capture_ids: [u16::MAX; 3],
                depth: 0,
                alternative_index: 0,
                negated_field_list_id: 0,
                bit_field: 0,
            },
        ];
        let mut pattern_map = vec![
            TSPatternEntry {
                step_index: 2,
                pattern_index: 1,
                is_rooted: true,
            },
            TSPatternEntry {
                step_index: 0,
                pattern_index: 0,
                is_rooted: true,
            },
            TSPatternEntry {
                step_index: 1,
                pattern_index: 2,
                is_rooted: false,
            },
        ];
        let mut patterns = vec![
            QueryPattern {
                steps: Slice {
                    offset: 0,
                    length: 2,
                },
                predicate_steps: Slice {
                    offset: 0,
                    length: 0,
                },
                start_byte: 0,
                end_byte: 10,
                is_non_local: false,
            },
            QueryPattern {
                steps: Slice {
                    offset: 2,
                    length: 1,
                },
                predicate_steps: Slice {
                    offset: 0,
                    length: 0,
                },
                start_byte: 10,
                end_byte: 20,
                is_non_local: false,
            },
            QueryPattern {
                steps: Slice {
                    offset: 1,
                    length: 1,
                },
                predicate_steps: Slice {
                    offset: 0,
                    length: 0,
                },
                start_byte: 20,
                end_byte: 30,
                is_non_local: false,
            },
        ];
        let mut step_offsets = vec![
            TSStepOffset {
                byte_offset: 0,
                step_index: 0,
            },
            TSStepOffset {
                byte_offset: 17,
                step_index: 1,
            },
        ];
        let mut negated_fields = vec![1u16, 0, 2, 0];
        // SAFETY: arrays mirror a 3-pattern query (rooted, wildcard-rooted,
        // predicate-only) and the language pointer is never dereferenced by
        // `from_arrays`.
        let core = unsafe {
            CoreQuery::from_arrays(
                &Array {
                    contents: steps.as_mut_ptr(),
                    size: 3,
                    capacity: 3,
                },
                &Array {
                    contents: pattern_map.as_mut_ptr(),
                    size: 3,
                    capacity: 3,
                },
                &Array {
                    contents: patterns.as_mut_ptr(),
                    size: 3,
                    capacity: 3,
                },
                &Array {
                    contents: step_offsets.as_mut_ptr(),
                    size: 2,
                    capacity: 2,
                },
                &Array {
                    contents: negated_fields.as_mut_ptr(),
                    size: 4,
                    capacity: 4,
                },
                Language::from_raw(std::ptr::null()),
            )
        };
        assert_eq!(core.steps.count(), StepId::new(3));
        assert!(core.steps[StepId::new(1)].done());
        assert_eq!(
            core.steps[StepId::new(2)].symbol,
            crate::Symbol::WILDCARD_SYMBOL
        );
        assert_eq!(core.pattern_map.len(), 2);
        assert_eq!(
            core.pattern_map[MappedPatternId(0)].step_index,
            StepId::new(2)
        );
        assert_eq!(
            core.pattern_map[MappedPatternId(0)].pattern_index,
            PatternId::new(1)
        );
        assert_eq!(
            core.pattern_map[MappedPatternId(1)].step_index,
            StepId::new(0)
        );
        assert_eq!(
            core.pattern_map[MappedPatternId(1)].pattern_index,
            PatternId::new(0)
        );
        assert_eq!(core.wildcard_root_pattern_count, MappedPatternId(1));
        assert_eq!(core.patterns.len(), 3);
        assert_eq!(
            core.patterns[PatternId::new(0)].steps.length,
            StepId::new(2)
        );
        assert_eq!(
            core.patterns[PatternId::new(1)].steps.offset,
            StepId::new(2)
        );
        assert_eq!(core.step_offsets.len(), 2);
        assert_eq!(core.step_offsets[0].byte_offset, 0);
        assert_eq!(core.step_offsets[0].step_index, StepId::new(0));
        assert_eq!(core.step_offsets[1].byte_offset, 17);
        assert_eq!(core.step_offsets[1].step_index, StepId::new(1));
        assert_eq!(core.negated_fields.get(0).collect::<Vec<_>>(), vec![1]);
        assert_eq!(core.negated_fields.get(2).collect::<Vec<_>>(), vec![2]);
    }

    /// Empty (NULL-contents) arrays must convert to empty indexed structures,
    /// exercising `Array::as_slice`'s null path under Miri.
    #[test]
    fn core_query_from_empty_arrays() {
        fn empty_array<T>() -> Array<T> {
            Array {
                contents: std::ptr::null_mut(),
                size: 0,
                capacity: 0,
            }
        }
        // SAFETY: empty arrays with NULL contents are valid mirrors, and the
        // language pointer is never dereferenced.
        let core = unsafe {
            CoreQuery::from_arrays(
                &empty_array(),
                &empty_array(),
                &empty_array(),
                &empty_array(),
                &empty_array(),
                Language::from_raw(std::ptr::null()),
            )
        };
        assert_eq!(core.steps.count(), StepId::new(0));
        assert_eq!(core.pattern_map.len(), 0);
        assert_eq!(core.patterns.len(), 0);
        assert!(core.step_offsets.is_empty());
        assert_eq!(core.wildcard_root_pattern_count, MappedPatternId(0));
    }

    /// `Array::index_mut` must write through to the underlying buffer; this is
    /// the only place tree-sitter's arrays are written through `contents`.
    #[test]
    fn array_index_mut_writes_through() {
        let mut v = vec![1u32, 2, 3];
        let mut a = Array {
            contents: v.as_mut_ptr(),
            size: 3,
            capacity: 3,
        };
        a[1] = 42;
        assert_eq!(v[1], 42);
    }
}

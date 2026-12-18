use std::ops::AddAssign;

use num::ToPrimitive;

use crate::CaptureQuantifier;
use crate::Language;
use crate::PATTERN_DONE_MARKER;
use crate::PatternId;
use crate::Query;
use crate::QueryError;
use crate::TextPredicateCapture;
use crate::ffi;
use crate::indexed;
use crate::indexed::CaptureId;
use crate::indexed::StepId;
use crate::pattern::PatternEntry;
use crate::predicate::PerPatternBuilder;
use crate::predicate_error;
use crate::utils::ArrayStr;
use crate::utils::SafeUpcast;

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

    pub(super) fn pattern_map_search(&self, needle: super::Symbol) -> Option<usize> {
        // dbg!(query_step::symbol_name(self, needle.0));
        let mut base_index = self.wildcard_root_pattern_count.to();
        let mut size: usize = self.pattern_map.len() - base_index;
        // dbg!(needle.to_usize(), base_index, size);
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
            base_index += 1;
            if base_index < self.pattern_map.len() {
                let pattern_entry: &PatternEntry = &self.pattern_map[base_index];
                symbol = self.steps[pattern_entry.step_index].symbol.to_usize();
            }
        }

        if needle.to_usize() == symbol {
            // dbg!(base_index);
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

impl Query {
    pub fn big(
        mut source: impl Iterator<Item = impl AsRef<str>>,
        language: Language,
    ) -> Result<Self, QueryError> {
        let s = source.next();
        let s = match &s {
            Some(s) => s.as_ref(),
            None => "",
        };
        let mut byte_offset = s.len();
        let mut query = Self::new(s, language.clone())?;
        for source in source {
            let source = source.as_ref();
            let step_offset = query.steps.count();
            let mut q = Self::new(source, language.clone())?;
            let mut capture_map = vec![];
            for c in q.capture_names {
                if let Some(i) = query.capture_names.iter().position(|x| x == c) {
                    capture_map.push(CaptureId::new(num::cast(i).unwrap()));
                } else {
                    capture_map.push(CaptureId::new(
                        num::cast(query.capture_names.len()).unwrap(),
                    ));
                    query.capture_names.push(c);
                }
            }
            let neg_map = query.negated_fields.extend(q.negated_fields);
            for s in q.steps.iter_mut() {
                s.remap_captures(&capture_map);
            }
            for s in q.steps.iter_mut() {
                s.remap_negative_fields(&neg_map);
            }
            let imm_pred_offset = query.immediate_predicates.len();
            query.immediate_predicates.extend(q.immediate_predicates);
            // TODO dedup imm preds

            for s in q.steps.iter_mut() {
                s.remap_imm_pred(imm_pred_offset);
            }
            query.steps.extend(q.steps);
            for quant in q.capture_quantifiers_vec {
                let mut q = vec![CaptureQuantifier::Zero; query.capture_names.len()];
                for (i, quant) in quant.into_iter().enumerate() {
                    q[capture_map[i].0 as usize] = quant;
                }
                query.capture_quantifiers_vec.push(q);
            }
            query
                .patterns
                .extend(q.patterns, step_offset, num::cast(byte_offset).unwrap());

            {
                let pat_offset = query.pattern_count() - 1;
                for (i, mut p) in q.pattern_map.into_iter().enumerate() {
                    if p.precomputed != 0 {
                        todo!()
                    }
                    p.pattern_index =
                        PatternId::new(p.pattern_index.to_usize() + pat_offset.to_usize());
                    p.step_index += step_offset;
                    if i < q.wildcard_root_pattern_count as usize {
                        query
                            .pattern_map
                            .insert(i + query.wildcard_root_pattern_count as usize, p);
                    } else {
                        query.pattern_map.push(p);
                    }
                }
            }

            for mut o in q.step_offsets {
                o.byte_offset += byte_offset.to_u32().unwrap();
                o.step_index.add_assign(step_offset);
                query.step_offsets.push(o);
            }

            query.wildcard_root_pattern_count += q.wildcard_root_pattern_count;

            for p in q.text_predicates.iter_mut() {
                for p in p {
                    p.remap(&capture_map);
                }
            }
            query.text_predicates.extend(q.text_predicates);
            q.property_predicates.check_empty();
            query.property_predicates.extend(q.property_predicates);
            q.general_predicates.check_empty();
            query.general_predicates.extend(q.general_predicates);
            q.property_settings.check_empty();
            query.property_settings.extend(q.property_settings);

            byte_offset = source.len();
        }

        if !query.pattern_map2.is_empty() {
            todo!()
        }
        if query.precomputed_patterns.is_some() {
            todo!()
        }

        if query.used_precomputed != 0 {
            todo!()
        }
        Ok(query)
    }

    pub fn new(source: &str, language: Language) -> Result<Self, QueryError> {
        let ptr: *mut ffi::TSQuery = crate::helpers::init_tsquery(source, language)?;
        // SAFETY: see the layout checks in `ffi_extra`
        let query: *mut super::ffi_extra::TSQuery = ptr.cast();
        let ptr = {
            struct TSQueryDrop(*mut ffi::TSQuery);
            impl Drop for TSQueryDrop {
                fn drop(&mut self) {
                    unsafe { ffi::ts_query_delete(self.0) }
                }
            }
            TSQueryDrop(ptr)
        };

        let string_count = unsafe { ffi::ts_query_string_count(ptr.0) };
        let capture_count = unsafe { ffi::ts_query_capture_count(ptr.0) };
        let pattern_count = unsafe { ffi::ts_query_pattern_count(ptr.0) as usize };
        // dbg!(string_count, capture_count, pattern_count, unsafe {
        //     (*query).steps.len()
        // });
        let mut capture_names = Vec::with_capacity(capture_count as usize);
        let mut capture_quantifiers_vec = Vec::with_capacity(pattern_count as usize);
        let mut text_predicates_vec = PerPatternBuilder::with_patt_count(pattern_count);
        let mut property_predicates_vec = PerPatternBuilder::with_patt_count(pattern_count);
        let mut property_settings_vec = PerPatternBuilder::with_patt_count(pattern_count);
        let mut general_predicates_vec = PerPatternBuilder::with_patt_count(pattern_count);
        let mut immediate_predicates = vec![];
        let mut immediate_pred_steps = vec![];

        // Build a vector of strings to store the capture names.
        for i in 0..capture_count {
            unsafe {
                let mut length = 0u32;
                let name =
                    ffi::ts_query_capture_name_for_id(ptr.0, i, std::ptr::addr_of_mut!(length))
                        .cast::<u8>();
                let name = std::slice::from_raw_parts(name, length as usize);
                let name = std::str::from_utf8_unchecked(name);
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

            text_predicates_vec.prep();
            property_predicates_vec.prep();
            property_settings_vec.prep();
            general_predicates_vec.prep();
            let mut immediate_matches_calls = vec![];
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
                            values.push(string_values[arg.value_id as usize]);
                        }
                        let p1 = super::indexed::CaptureId::new(p[1].value_id);
                        text_predicates_vec.push(TextPredicateCapture::AnyString(
                            p1,
                            values
                                .iter()
                                .map(|x| (*x).to_string().into())
                                .collect::<Vec<_>>()
                                .into(),
                            is_positive,
                        ));
                    }
                    "EQ?" | "NOT-EQ?" | "MATCH?" | "ANY" => {
                        let p1 = string_values[p[1].value_id as usize].to_string();
                        immediate_matches_calls.push((operator_name, p1));
                    }
                    _ => general_predicates_vec.push(crate::predicate::QueryPredicate {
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

            let next_pat_index = i + 1;
            let max_pattern_byte = if next_pat_index < pattern_count {
                let b =
                    unsafe { ffi::ts_query_start_byte_for_pattern(ptr.0, next_pat_index as u32) };
                (b + 1) as usize
            } else {
                source.len()
            };
            crate::immediate_preds::compute_immediate_preds(
                i,
                max_pattern_byte,
                source,
                query,
                immediate_matches_calls,
                row,
                &mut immediate_predicates,
                &mut immediate_pred_steps,
                pattern_count,
            )?;
            // property_predicates_vec.push(property_predicates.into());
            // property_settings_vec.push(property_settings.into());
            // general_predicates_vec.push(general_predicates.into());
        }

        let text_predicates = text_predicates_vec.build();
        let general_predicates = general_predicates_vec.build();
        let property_predicates = property_predicates_vec.build();
        let property_settings = property_settings_vec.build();

        let step_offsets = unsafe { &(*query).step_offsets }.into();
        // log::trace!("{}", ptr);
        let steps: indexed::Steps = unsafe { &(*query).steps }.into();
        let patterns: indexed::Patterns = unsafe { &(*query).patterns }.into();
        let pattern_map: Vec<PatternEntry> = unsafe { &(*query).pattern_map }.into();
        #[allow(clippy::if_same_then_else)] // all branches currently discard the entry
        let pattern_map2 = pattern_map
            .iter()
            .filter_map(|x| {
                if steps[x.step_index].done() {
                    None
                } else if steps[x.step_index].depth > 0 {
                    None
                    // let step_index = patterns[x.pattern_index].steps.offset;
                    // assert_eq!(steps[step_index].depth, 0);
                    // Some(PatternEntry {
                    //     step_index,
                    //     pattern_index: x.pattern_index,
                    //     is_rooted: x.is_rooted,
                    //     precomputed: x.precomputed,
                    // })
                } else {
                    None
                }
            })
            .collect();
        // dbg!(&patterns);
        let mut enabled_pattern_map = vec![];
        let mut enabled_pattern_count = 0;
        for i in 0..patterns.len() {
            let i = PatternId::new(i);
            assert_ne!(patterns[i].steps.length, StepId::new(0));
            if patterns[i].is_empty() {
                enabled_pattern_map.push(u16::MAX);
                continue;
            }
            enabled_pattern_map.push(enabled_pattern_count);
            enabled_pattern_count += 1;
        }
        let mut query = Query {
            steps,
            pattern_map,
            pattern_map2,
            patterns,
            step_offsets,
            negated_fields: unsafe { &(*query).negated_fields }.into(),
            language: unsafe { ffi::ts_language_copy((*query).language) },
            wildcard_root_pattern_count: unsafe { (*query).wildcard_root_pattern_count },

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
            enabled_pattern_count,
        };
        for (s, i) in immediate_pred_steps {
            if query.steps.set_immediate_pred(s, i as u32) {}
        }
        std::mem::forget(ptr);
        log::info!("\n{}", query);
        Ok(query)
    }

    pub fn with_precomputed(
        query: &str,
        language: Language,
        precomputeds: impl ArrayStr,
    ) -> Result<(Self, Self), QueryError> {
        let source = &(format!(
            "{}\n\n{}",
            precomputeds
                .iter()
                .map(|x| format!("{}\n", x))
                .collect::<String>(),
            query
        ));
        log::trace!("parse query");
        let query = Self::new(source, language)?;

        log::trace!("prepare subqueries");
        let mut precomputed_patterns = crate::subpatterns::PrecomputedPatterns::default();

        for i in query
            .enabled_pattern_map
            .iter()
            .copied()
            .filter(|x| *x != u16::MAX)
            .take(precomputeds.len())
        {
            let i = i as usize;
            precomputed_patterns.add_precomputed_pattern(&query, PatternId::new(i));
        }

        precomputed_patterns.finish_preparation();

        let max_sub_len = precomputed_patterns.max_sub_len;
        let mut query = query;
        query.precomputed_patterns = Some(precomputed_patterns);

        let precomp_len = precomputeds.len();
        if max_sub_len > 0 {
            log::trace!("started searching for subqueries");
            crate::subpatterns::find_precomputed_uses(&mut query, precomputeds);
            log::trace!("finished searching for subqueries");
        }
        let mut precomp = query.clone();
        for i in precomp
            .enabled_pattern_map
            .iter()
            .copied()
            .filter(|x| *x != u16::MAX)
            .skip(precomp_len)
            .collect::<Vec<_>>()
        {
            let i = i as usize;
            precomp.disable_pattern(PatternId::new(i));
        }
        precomp.used_precomputed = (1 << precomp_len) - 1;
        log::trace!("finished precomp building");

        for i in query
            .enabled_pattern_map
            .iter()
            .copied()
            .filter(|x| *x != u16::MAX)
            .take(precomp_len)
            .collect::<Vec<_>>()
        {
            let i = i as usize;
            query.disable_pattern(PatternId::new(i));
        }

        log::trace!("finished query building");

        Ok((precomp, query))
    }

    pub fn disable_pattern(&mut self, pattern_index: PatternId) {
        for (i, pattern) in self.pattern_map.iter().enumerate() {
            if pattern.pattern_index == pattern_index
                && i < self.wildcard_root_pattern_count as usize
            {
                self.wildcard_root_pattern_count -= 1;
                break;
            }
        }
        if self.enabled_pattern_map[pattern_index.to_usize()] != u16::MAX {
            self.enabled_pattern_count -= 1;
            self.enabled_pattern_map[pattern_index.to_usize()] = u16::MAX;
            for m in &mut self.enabled_pattern_map[pattern_index.to_usize()..] {
                if *m != u16::MAX {
                    *m -= 1;
                }
            }
        }
        // Remove the given pattern from the pattern map. Its steps will still
        // be in the `steps` array, but they will never be read.
        self.pattern_map
            .retain(|pattern| pattern.pattern_index != pattern_index)
        // TODO check if the quantifier vec should also be updated
    }

    pub fn quant(&self, pid: PatternId, cid: CaptureId) -> CaptureQuantifier {
        self.capture_quantifiers_vec[pid.to_usize()][cid.to_usize()]
    }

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

    pub fn pattern_count(&self) -> usize {
        self.patterns.len()
    }

    pub fn enabled_pattern_count(&self) -> usize {
        self.enabled_pattern_count as usize
    }

    pub fn enabled_pattern_index(&self, pid: PatternId) -> Option<u16> {
        // log::error!("{:?}", self.enabled_pattern_map);
        // log::error!("{}", pid.to_usize());
        let i = self.enabled_pattern_map[pid.to_usize()];
        (i != u16::MAX).then_some(i)
    }

    #[allow(clippy::result_large_err)]
    pub fn with_one_pattern_enabled(mut self, i: u16) -> Result<Self, Self> {
        if i == u16::MAX
            || self.enabled_pattern_count() == 0
            || self.enabled_pattern_count() <= i as usize
        {
            return Err(self);
        }
        self.wildcard_root_pattern_count = if i < self.wildcard_root_pattern_count {
            1
        } else {
            0
        };
        let pattern = self.pattern_map.swap_remove(i as usize);
        self.enabled_pattern_map[pattern.pattern_index.to_usize()] = 0;
        for pattern in self.pattern_map.drain(..) {
            self.enabled_pattern_map[pattern.pattern_index.to_usize()] = u16::MAX;
        }
        self.pattern_map = vec![pattern];
        Ok(self)
    }

    pub fn get_each_pat_start_byte(&self) -> Vec<usize> {
        let mut r = vec![];
        for (i, j) in self.enabled_pattern_map.iter().enumerate() {
            if *j != u16::MAX {
                r.push(self.patterns[PatternId::new(i)].start_byte as usize);
            }
        }
        r
    }
    pub fn capture_index_for_name(&self, name: &str) -> Option<CaptureId> {
        self.capture_names
            .iter()
            .position(|x| x == name)
            .map(|i| CaptureId::new(i as u32))
    }

    pub fn capture_quantifiers(
        &self,
        index: usize,
    ) -> impl std::ops::Index<usize, Output = CaptureQuantifier> {
        self.capture_quantifiers_vec[index].clone()
    }

    pub fn capture_name(&self, i: CaptureId) -> &'static str {
        self.capture_names[i.to_usize()]
    }
}

use std::fmt::Debug;
use std::hash::Hash;
use std::hash::Hasher;
use std::ops::Index;

use tree_sitter::ffi::TSFieldId;

use crate::PatternId;
use crate::Precomps;
use crate::Query;
use crate::Symbol;
use crate::indexed::StepId;
use crate::utils::ArrayStr;

impl Query {
    pub fn with_precomputed(
        query: &str,
        language: tree_sitter::Language,
        precomputeds: impl ArrayStr,
    ) -> Result<(Self, Self), tree_sitter::QueryError> {
        // Build the combined source containing precomputed patterns followed by the main query,
        // remembering where each precomputed pattern is.
        let mut source = String::new();
        let mut precomputed_ranges = Vec::with_capacity(precomputeds.len());
        for p in precomputeds.iter() {
            let start = source.len();
            source.push_str(p);
            source.push('\n');
            precomputed_ranges.push(start..source.len());
        }
        source.push_str("\n\n");
        source.push_str(query);
        let source = &source;
        log::trace!("parse query");
        let mut query = Self::new(source, language)?;
        log::trace!("pattern_map: {:?}", &query.pattern_map);

        // `prepare_precomp` relies on each precomputed source being exactly one pattern.
        query.check_precomputed_are_single_patterns(source, &precomputed_ranges)?;

        // Prepare precomputed sub‑patterns
        log::trace!("prepare subqueries");
        let precomputed_patterns = prepare_precomp(&query, &precomputeds);
        let max_sub_len = precomputed_patterns.max_sub_len;
        query.precomputed_patterns = Some(precomputed_patterns);

        // Precomputed pattern IDs are recorded, but we do not set `precomputed` bits on the pattern entries themselves.
        // The actual bitsets indicating which precomputed patterns are used by each pattern are populated later by `find_precomputed_uses`.

        // Optionally run the sub‑pattern matcher if there are any steps to hash
        let precomp_len = precomputeds.len();
        if max_sub_len > 0 {
            log::trace!("started searching for subqueries");
            crate::subpatterns::find_precomputed_uses(&mut query, precomputeds);
            log::trace!("finished searching for subqueries");
        }

        // Split the query into two: one containing only the precomputed patterns, the other the rest.
        let precomputed_ids = query.precomputed_pattern_ids().to_vec();
        let mut precomp = query.clone();
        let others = (query.pattern_map.iter())
            .map(|e| e.pattern_index)
            .filter(|pid| !precomputed_ids.contains(pid))
            .collect::<Vec<_>>();
        for pid in others {
            precomp.disable_pattern(pid);
        }
        for pid in precomputed_ids {
            query.disable_pattern(pid);
        }
        // Mark which precomputed patterns are used in the precomp query
        precomp.used_precomputed = (1 << precomp_len) - 1;
        log::trace!("finished query building");
        debug_assert_eq!(precomp.check_invariants(), Ok(()));
        debug_assert_eq!(query.check_invariants(), Ok(()));
        Ok((precomp, query))
    }
}

impl Query {
    /// Checks that each precomputed source, found at `ranges` of `source`, compiled to exactly
    /// one pattern. Predicate-only patterns (`(#EQ? ...)` after a pattern) are not counted.
    fn check_precomputed_are_single_patterns(
        &self,
        source: &str,
        ranges: &[std::ops::Range<usize>],
    ) -> Result<(), tree_sitter::QueryError> {
        for (i, range) in ranges.iter().enumerate() {
            let count = (self.pattern_map.iter())
                .filter(|e| range.contains(&(self.patterns[e.pattern_index].start_byte as usize)))
                .count();
            if count != 1 {
                return Err(tree_sitter::QueryError {
                    row: source[..range.start].matches('\n').count(),
                    column: 0,
                    offset: range.start,
                    message: format!(
                        "Precomputed pattern {i} must be exactly one pattern, found {count}"
                    ),
                    kind: tree_sitter::QueryErrorKind::Structure,
                });
            }
        }
        Ok(())
    }

    /// Ids of the patterns registered as precomputed, the index is their rank.
    fn precomputed_pattern_ids(&self) -> &[PatternId] {
        (self.precomputed_patterns.as_ref()).map_or(&[], |p| p.pattern_ids())
    }

    /// Ids of the enabled precomputed patterns, ordered by rank.
    ///
    /// The rank of a precomputed pattern is the [`Query::enabled_pattern_index`] it gets once
    /// all the other patterns are disabled (as in the `precomp` query of
    /// [`Query::with_precomputed`]): disabling patterns preserves the relative order of the
    /// remaining ones. Hence, bit `rank` of `PatternEntry::precomputed` tells that the pattern
    /// includes the precomputed pattern `m.pattern_index` of a match in `precomp`
    /// such that `precomp.enabled_pattern_index(m.pattern_index) == rank`.
    fn precomputed_pattern_ids_by_rank(&self) -> Vec<PatternId> {
        let mut ids = (self.precomputed_pattern_ids().iter().copied())
            .filter(|pid| self.enabled_pattern_index(*pid).is_some())
            .collect::<Vec<_>>();
        ids.sort_by_key(|pid| self.enabled_pattern_map[pid.to_usize()]);
        ids
    }
}

fn prepare_precomp(query: &Query, precomputeds: &impl ArrayStr) -> PrecomputedPatterns {
    let mut precomputed_patterns = crate::subpatterns::PrecomputedPatterns::default();

    let mut mapped_patts = (query.enabled_pattern_map.iter().copied())
        .filter(|x| x.present())
        .collect::<Vec<_>>();
    mapped_patts.sort_by_key(|x| query.pattern_map[*x].pattern_index.to_usize());
    for i in mapped_patts.into_iter().take(precomputeds.len()) {
        let pid = query.pattern_map[i].pattern_index;
        precomputed_patterns.add_precomputed_pattern(query, pid);
    }

    precomputed_patterns.finish_preparation();
    precomputed_patterns
}

#[derive(Default, Debug, Clone)]
pub(crate) struct PrecomputedPatterns {
    /// Ids of the precomputed patterns, in registration order.
    pids: Vec<PatternId>,
    map: Vec<(u64, PatternId)>,
    intermediate_hashes: Vec<u64>,
    pub(crate) max_sub_len: u16,
}

/// WIP genericise PrecomputedPatterns for testing purposes
struct SubFinder<I, T, const INTERM: u16> {
    map: Vec<(T, I)>,
    #[allow(dead_code)] // TODO fix the bug making it unusable
    intermediate_hashes: Vec<u64>,
    max_sub_len: u16,
}

impl<I, T, const INTERM: u16> SubFinder<I, T, INTERM> {
    #[allow(unused)]
    pub(crate) fn register_subs<Q, SId, F>(&mut self, query: &Q, subid: I, get_sid: F)
    where
        Q: Index<I> + Index<SId>,
        F: Fn(&<Q as Index<I>>::Output) -> SId,
    {
        let pattern = &query[subid];
        let hasher = IncHasher(std::hash::DefaultHasher::new(), 0);

        let mut stack = vec![(hasher, get_sid(pattern))];

        loop {
            let Some((hasher, id)) = stack.pop() else {
                return;
            };
            let step = &query[id];

            let k = todo!();
            let len = todo!(); //pattern.steps.length.0

            self.map.push((k, subid));
            self.max_sub_len = self.max_sub_len.max(len);
        }
    }
}

#[allow(dead_code)] // TODO fix the bug making it unusable
struct PrecomputedPatterns2(SubFinder<PatternId, u64, { PrecomputedPatterns2::INTERM }>);
impl PrecomputedPatterns2 {
    const INTERM: u16 = 1;
}
#[derive(Clone)]
struct IncHasher(std::hash::DefaultHasher, u16);

impl Debug for IncHasher {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("IncHasher")
            .field(&format_args!("{:?}", self.0.finish()))
            .field(&self.1)
            .finish()
    }
}

impl IncHasher {
    #[allow(dead_code)] // TODO fix the bug making it unusable
    fn maybe_inc<'a>(&'a mut self, inc_v: &mut Vec<u64>) -> &'a mut std::hash::DefaultHasher {
        if self.1 == PrecomputedPatterns::INTERM {
            self.1 = Default::default();
            inc_v.push(self.0.clone().finish());
        } else {
            self.1 += 1;
        }
        &mut self.0
    }
}
#[allow(dead_code)] // TODO fix the bug making it unusable
impl IncHasher {
    fn inc<'a>(&'a mut self, _inc_v: &mut Vec<u64>) -> &'a mut std::hash::DefaultHasher {
        // TODO debug to enable skipping some intermediate hashing
        // if self.1 % PrecomputedPatterns::INTERM == 1 {
        //     inc_v.push(self.0.clone().finish());
        // }
        self.1 += 1;
        &mut self.0
    }
    fn div(&self) -> Self {
        let mut s = self.clone();
        s.1 += 1;
        s
    }
}

impl PrecomputedPatterns {
    pub(crate) fn pattern_ids(&self) -> &[PatternId] {
        &self.pids
    }

    const INTERM: u16 = 1; // TODO the other numbers do not always works, need some unit tests for a generic PrecomputedSlices
    pub(crate) fn add_precomputed_pattern(&mut self, query: &Query, patternid: PatternId) {
        let pattern = &query.patterns[patternid];
        let stepid = pattern.steps.offset;
        assert!(query.steps.contains_slice(&pattern.steps));
        assert!(!self.pids.contains(&patternid), "already registered");
        self.pids.push(patternid);
        let hasher = IncHasher(std::hash::DefaultHasher::new(), 0);
        let mut stack = vec![(hasher, stepid)];
        loop {
            let Some((mut hasher, id)) = stack.pop() else {
                return;
            };
            // TODO debug to enable skipping some intermediate hashing
            // if hasher.1 % PrecomputedPatterns::INTERM == 0 {
            self.intermediate_hashes.push(hasher.0.clone().finish());
            // }
            let step = &query.steps[id];
            if step.done() {
                // finish current
                let k = hasher.0.finish();
                log::trace!("{}:{} {:?}", file!(), line!(), (k, patternid, id));
                self.map.push((k, patternid));
                self.max_sub_len = self.max_sub_len.max(hasher.1);
                continue;
            }
            if let Some(_alt) = step.alternative_index() {
                unimplemented!("WIP just simple precomputing for now, no quantifiers");
                // branch
                // - forward is a ? or * quant
                // - backward is a + or * quant
            } else {
                hash_single_step(query, id, false, false, true, &mut hasher.0);
                hasher.1 += 1;
            }
            let mut id = id;
            id.inc();
            stack.push((hasher, id));
        }
    }

    pub(crate) fn finish_preparation(&mut self) {
        self.intermediate_hashes.sort();
        self.intermediate_hashes.dedup();
        self.intermediate_hashes.shrink_to_fit();
    }

    pub(crate) fn matches(&self, query: &Query, stepid: StepId) -> Vec<PatternId> {
        log::trace!("matching subpatts starting at stepid {}", stepid);
        let mut res = vec![];
        let hasher = IncHasher(std::hash::DefaultHasher::new(), 0);
        let mut stack = vec![(hasher, stepid)];
        loop {
            let Some((hasher, id)) = stack.pop() else {
                return res;
            };
            if hasher.1 >= self.max_sub_len {
                // TODO every x steps check if there is a sub that will be matched,
                // need to do this preparation in the add step
                continue;
            }
            // TODO debug to enable skipping some intermediate hashing
            // hasher.1 % PrecomputedPatterns::INTERM == 0 &&
            if hasher.1 > 0 {
                let hash = hasher.0.clone().finish();
                if self.intermediate_hashes.binary_search(&hash).is_err() {
                    continue;
                }
            }
            if id != stepid {
                // nothing to do on first step ?
                let k = hasher.0.clone().finish();
                // retrieve subquery pid with the right hash
                let iter = self.map.iter().filter_map(|(h, p)| (k == *h).then_some(p));
                res.extend(iter);
            }
            let step = &query.steps[id];
            if step.done() {
                // finished
                let k = hasher.0.finish();
                let iter = self.map.iter().filter_map(|(h, p)| (k == *h).then_some(p));
                res.extend(iter);
                continue;
            }
            if id != stepid && step.depth <= query.steps[stepid].depth {
                // redundant outside of continue stmt
                // should stop to avoid matching more than expected
                let k = hasher.0.finish();
                let iter = self.map.iter().filter_map(|(h, p)| (k == *h).then_some(p));
                res.extend(iter);
                continue;
            }
            if id != stepid {
                // branch for subquery starting at next step
                let mut id = id;
                id.inc();
                stack.push((hasher.clone(), id));
            }
            // A step constrained by an immediate predicate is also included in a precomputed
            // step without that predicate (but not the other way around).
            let pred_variants: &[bool] = if step.has_immediate_pred() {
                &[true, false]
            } else {
                &[true]
            };
            for &pred in pred_variants {
                macro_rules! hsh {
                    () => {
                        hsh!([false, false]);
                        hsh!(last_child);
                        hsh!(immediate);
                        if step.is_immediate() && step.is_last_child() {
                            hsh!([true, true]);
                            hsh!(hash_single_step, true, true);
                        }
                    };
                    (field, $imm:expr, $last:expr) => {
                        if step.field != 0 {
                            hsh!(hash_single_step1, $imm, $last);
                        }
                    };
                    (symbol, $imm:expr, $last:expr) => {
                        if step.symbol != Symbol::END {
                            hsh!(hash_single_step2, $imm, $last);
                        }
                    };
                    (field & symbol, $imm:expr, $last:expr) => {
                        if step.field != 0 && step.symbol != Symbol::END {
                            hsh!(hash_single_step12, $imm, $last);
                        }
                    };
                    (last_child) => {
                        if step.is_last_child() {
                            hsh!([false, true]);
                            hsh!(hash_single_step, false, true);
                        }
                    };
                    (immediate) => {
                        if step.is_immediate() {
                            hsh!([true, false]);
                            hsh!(hash_single_step, true, false);
                        }
                    };
                    ([$imm:expr, $last:expr]) => {
                        hsh!(field, $imm, $last);
                        hsh!(symbol, $imm, $last);
                        hsh!(field & symbol, $imm, $last);
                    };
                    ($f:ident, $imm:expr, $last:expr) => {
                        let mut hasher = hasher.clone();
                        // hasher.1 += 1; // TODO intermediate hashing
                        $f(query, id, $imm, $last, pred, &mut hasher.0);
                        let mut id = id;
                        id.inc();
                        stack.push((hasher, id));
                    };
                }
                hsh!();
                let mut hasher = hasher.clone();
                hash_single_step(query, id, false, false, pred, &mut hasher.0);
                let mut id = id;
                id.inc();
                stack.push((hasher, id));
            }
        }
        // self.matches_aux(stepid, stepid, query, hasher, &mut res);
        // TODO add eq impl to avoid collisions
    }

    #[allow(dead_code)] // TODO fix the bug making it unusable
    #[allow(clippy::if_same_then_else)] // WIP: branches after `return` are not yet implemented
    fn matches_aux(
        &self,
        stepid: StepId,
        mut id: StepId,
        query: &Query,
        mut hasher: IncHasher,
        res: &mut Vec<PatternId>,
    ) {
        // TODO debug to enable skipping some intermediate hashing
        // if hasher.1 % PrecomputedPatterns::INTERM == 1
        //     && !self
        //         .intermediate_hashes
        //         .contains(&hasher.0.clone().finish())
        // {
        //     return;
        // }

        if id != stepid {
            let k = hasher.0.clone().finish();
            let iter = self.map.iter().filter_map(|(h, p)| (k == *h).then_some(p));
            res.extend(iter);
        }
        loop {
            let step = &query.steps[id];
            if hasher.1 >= stepid.0 + self.max_sub_len + 5 {
                // TODO every x steps check if there is a sub that will be matched,
                // need to do this preparation in the add step
                return;
            } else if step.done() {
                // finished
                let k = hasher.0.finish();
                log::trace!("{}:{}: {:?}", file!(), line!(), (k, id));
                let iter = self.map.iter().filter_map(|(h, p)| (k == *h).then_some(p));
                res.extend(iter);
                return;
            } else if id != stepid && step.depth <= query.steps[stepid].depth {
                // should stop to avoid matching more than expected
                let k = hasher.0.finish();
                log::trace!("{}:{}: {:?}", file!(), line!(), (k, id));
                let iter = self.map.iter().filter_map(|(h, p)| (k == *h).then_some(p));
                res.extend(iter);
                return;
            } else if let Some(_alt) = step.alternative_index() {
                // branch
                // WIP for now skip complex queries
                return;
                // TODO handle complex queries
                // if alt < stepid {
                //     // should probably break
                // } else if step.is_pass_through() {
                // } else if step.is_dead_end() {
                // }
            } else {
                if id != stepid {
                    // prevents skipping first step
                    let mut id = id;
                    id.inc();
                    self.matches_aux(stepid, id, query, hasher.clone(), res);
                }
                if step.field != 0 {
                    let mut hasher = hasher.div();
                    hash_single_step1(query, id, false, false, true, &mut hasher.0);
                    let mut id = id;
                    id.inc();
                    self.matches_aux(stepid, id, query, hasher, res);
                }
                if step.symbol != Symbol::END {
                    let mut hasher = hasher.div();
                    hash_single_step2(query, id, false, false, true, &mut hasher.0);
                    let mut id = id;
                    id.inc();
                    self.matches_aux(stepid, id, query, hasher, res);
                }
                if step.symbol != Symbol::END {
                    let mut hasher = hasher.div();
                    hash_single_step12(query, id, false, false, true, &mut hasher.0);
                    let mut id = id;
                    id.inc();
                    self.matches_aux(stepid, id, query, hasher, res);
                }
                if step.is_immediate() {
                    todo!()
                }
                hash_single_step(query, id, false, false, true, &mut hasher.0);
            }
            id.inc();
        }
    }
}

// Considers all relevant attributes of current step
fn hash_single_step(
    query: &Query,
    stepid: StepId,
    imm: bool,
    last: bool,
    pred: bool,
    hasher: &mut std::hash::DefaultHasher,
) {
    let step = &query.steps[stepid];
    log::trace!(
        "hash_single_step {:?}: ({:?}/{:?}) {}",
        step.field(),
        step.supertype_symbol(),
        step.symbol,
        if step.is_named() { "named" } else { "" }
    );
    step.is_dead_end().hash(hasher);
    if !imm { step.is_immediate() } else { false }.hash(hasher);
    step.is_pass_through().hash(hasher);
    if !last { step.is_last_child() } else { false }.hash(hasher);
    step.field().hash(hasher);
    step.normed_alternative_index(stepid).hash(hasher);
    step.supertype_symbol().hash(hasher);
    step.symbol.hash(hasher);
    if pred { step.immediate_pred() } else { None }.hash(hasher);
    step.is_named().hash(hasher);
}

// similar to `hash_single_step`, but ignore field
fn hash_single_step1(
    query: &Query,
    stepid: StepId,
    imm: bool,
    last: bool,
    pred: bool,
    hasher: &mut std::hash::DefaultHasher,
) {
    let step = &query.steps[stepid];
    log::trace!(
        "hash_single_step1 ({:?}/{:?}) {}",
        step.supertype_symbol(),
        step.symbol,
        if step.is_named() { "named" } else { "" }
    );
    step.is_dead_end().hash(hasher);
    if !imm { step.is_immediate() } else { false }.hash(hasher);
    step.is_pass_through().hash(hasher);
    if !last { step.is_last_child() } else { false }.hash(hasher);
    Option::<TSFieldId>::hash(&None, hasher);
    step.normed_alternative_index(stepid).hash(hasher);
    step.supertype_symbol().hash(hasher);
    step.symbol.hash(hasher);
    if pred { step.immediate_pred() } else { None }.hash(hasher);
    step.is_named().hash(hasher);
}

// similar to `hash_single_step`, but ignores symbol
fn hash_single_step2(
    query: &Query,
    stepid: StepId,
    imm: bool,
    last: bool,
    pred: bool,
    hasher: &mut std::hash::DefaultHasher,
) {
    let step = &query.steps[stepid];
    log::trace!(
        "hash_single_step2 {:?}: ({:?}/) {}",
        step.field(),
        step.supertype_symbol(),
        if step.is_named() { "named" } else { "" }
    );
    step.is_dead_end().hash(hasher);
    if !imm { step.is_immediate() } else { false }.hash(hasher);
    step.is_pass_through().hash(hasher);
    if !last { step.is_last_child() } else { false }.hash(hasher);
    step.field().hash(hasher);
    step.normed_alternative_index(stepid).hash(hasher);
    step.supertype_symbol().hash(hasher);
    Symbol::END.hash(hasher);
    if pred { step.immediate_pred() } else { None }.hash(hasher);
    true.hash(hasher);
}

// similar to `hash_single_step`, but ignores symbol and field
fn hash_single_step12(
    query: &Query,
    stepid: StepId,
    imm: bool,
    last: bool,
    pred: bool,
    hasher: &mut std::hash::DefaultHasher,
) {
    let step = &query.steps[stepid];
    log::trace!(
        "hash_single_step12 {:?}: ({:?}/{:?}) {}",
        step.field(),
        step.supertype_symbol(),
        step.symbol,
        if step.is_named() { "named" } else { "" }
    );
    step.is_dead_end().hash(hasher);
    if !imm { step.is_immediate() } else { false }.hash(hasher);
    step.is_pass_through().hash(hasher);
    if !last { step.is_last_child() } else { false }.hash(hasher);
    Option::<TSFieldId>::hash(&None, hasher);
    step.normed_alternative_index(stepid).hash(hasher);
    step.supertype_symbol().hash(hasher);
    Symbol::END.hash(hasher);
    if pred { step.immediate_pred() } else { None }.hash(hasher);
    true.hash(hasher);
}

/// Sets `PatternEntry::precomputed` of the patterns that are not precomputed themselves.
///
/// Bit `k` means that the precomputed pattern of rank `k` is included in the pattern,
/// see [`Query::precomputed_pattern_ids_by_rank`]: it is its `enabled_pattern_index`
/// in the `precomp` query. `k` is **not** a [`PatternId`] (predicate-only patterns also
/// take ids) and not always the position in `precomputeds` either (`pattern_map` is
/// ordered by root symbol).
pub(crate) fn find_precomputed_uses(query: &mut Query, precomputeds: impl ArrayStr) {
    query.used_precomputed = Precomps::MAX;
    debug_assert_eq!(query.precomputed_pattern_ids().len(), precomputeds.len());
    let ranks = query.precomputed_pattern_ids_by_rank();
    let rank_of = |pid: PatternId| ranks.iter().position(|x| *x == pid).unwrap();
    for i in query
        .enabled_pattern_map
        .iter()
        .copied()
        .filter(|x| x.present())
        .skip(precomputeds.len())
    {
        let patid = query.pattern_map[i].pattern_index;
        log::trace!("{}:{} i:{:?} pid:{}", file!(), line!(), i, patid);
        let slice = &query.patterns[patid].steps;
        let mut j = slice.offset;
        let mut res = vec![];
        while j < slice.offset + slice.length {
            let step = &query.steps[j];
            if let Some(alt) = step.alternative_index() {
                if alt < j {
                    assert!(step.is_pass_through());
                    // assert!(step.alternative_is_immediate());
                    assert!(!step.alternative_is_skip());
                    // loop
                    // We do not go through loops because additional steps are not required.
                    // If we did consider loops, it would break our simple method in certain cases.
                    // For example, (a (b)+) is not included in (a (b) . (b)),
                    // because (a (b)) is accepted by the first pattern but not by the second.
                    // NOTE it follows the same observation as optional steps.
                    j.inc();
                } else if step.is_dead_end() {
                    unreachable!("should not be possible, the query compilation might have changed")
                } else {
                    let i = alt;
                    let s = &query.steps[StepId::new(i.0.checked_sub(1).unwrap())];
                    if s.is_dead_end() {
                        // alternative
                        // the step array should look like:
                        //  ...
                        //  j: (alternative: i)
                        // ...
                        //  i-1: (dead_end, alternative: k)
                        //  i: ...
                        // ...
                        //  k: ...
                        j = s.alternative_index().unwrap();
                        // we completely skip the alternatives
                        continue;
                    }
                    // optional
                    // We do not consider optional steps, it would break our simple method in certain cases.
                    // For example, (a (b)?) is not subtree-included in (b).
                    // NOTE By subtree-included, I mean inclusion for any subtree.
                    //   For all tree t, A is subtree-included in B iff A accepts t and B accepts t or a subtree of t.
                    j = alt;
                }
                continue;
            }
            assert!(!step.is_pass_through()); // still don't know if fine or what to do
            assert!(!step.is_dead_end()); // still don't know if fine or what to do
            let precomputed_patterns = query.precomputed_patterns.as_ref().unwrap();
            let r = precomputed_patterns.matches(&*query, j);
            res.extend(r.into_iter().map(|x| (x, j)));
            j.inc();
        }
        if let Some(m_pat) = &mut query
            .pattern_map
            .iter_mut()
            .find(|x| x.pattern_index == patid)
        {
            assert_eq!(m_pat.precomputed, 0);
            for (pid, _) in &res {
                let rank = rank_of(*pid);
                assert!(
                    rank < Precomps::BITS as usize,
                    "too many precomputed patterns"
                );
                m_pat.precomputed |= 1 << rank as Precomps;
            }
            log::debug!(
                "found subpatts [{:0>16b}] for pattern {:?}",
                m_pat.precomputed,
                i
            );
            query.used_precomputed &= m_pat.precomputed;
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::indexed::MappedPatternId;

    use super::*;

    fn java() -> tree_sitter::Language {
        tree_sitter_java::language()
    }

    /// `(precomp, rest)` for the given precomputed patterns and query.
    fn split(precomputeds: &[&str], query: &str) -> (Query, Query) {
        Query::with_precomputed(query, java(), precomputeds).unwrap()
    }

    /// Bitset of the precomputed patterns found in pattern number `pid` of the whole query
    /// (precomputed patterns come first, so `pid` counts them).
    #[track_caller]
    fn bits(q: &Query, pid: usize) -> Precomps {
        q.pattern_map
            .iter()
            .find(|e| e.pattern_index == PatternId::new(pid))
            .unwrap_or_else(|| {
                dbg!(&q.pattern_map);
                panic!("pattern {pid} is not in the pattern map")
            })
            .precomputed
    }

    #[test]
    fn wildcard_root_precomputed_pattern_matches_a_wildcard_root_context_pattern() {
        let (_, rest) = split(&["(_) @p"], "(identifier) @a\n(_) @w");
        // pattern 0 is the precomputed one, 1 and 2 come from the query
        assert_eq!(
            bits(&rest, 2),
            0b1,
            "(_) is structurally identical to (_) @p"
        );
    }

    #[test]
    fn wildcard_root_precomputed_pattern_matches_a_nested_wildcard() {
        let (_, rest) = split(&["(_) @p"], "(method_declaration (_) @b)");
        assert_eq!(bits(&rest, 1), 0b1);
    }

    #[test]
    fn wildcard_root_pattern_count_is_split_between_precomp_and_rest() {
        // pattern 0 (precomputed) and pattern 2 are wildcard rooted, pattern 1 is not
        let (precomp, rest) = split(&["(_) @p"], "(identifier) @a\n(_) @w");

        assert_eq!(precomp.pattern_count(), 3);
        assert_eq!(precomp.enabled_pattern_count(), 1);
        assert_eq!(precomp.wildcard_root_pattern_count(), 1);

        assert_eq!(rest.pattern_count(), 3);
        assert_eq!(rest.enabled_pattern_count(), 2);
        assert_eq!(rest.wildcard_root_pattern_count(), 1);
    }

    #[test_log::test]
    fn precomp_used_precomputed_is_always_the_full_mask() {
        let (precomp, rest) = split(&["(identifier) @p"], "(class_declaration) @w");
        // `precomp` is built *from* the precomputed patterns, it always reports using all of
        // them regardless of whether `rest` actually contains a match for them.
        assert_eq!(precomp.used_precomputed, 0b1);
        assert_eq!(rest.used_precomputed, 0b0);
    }

    #[test_log::test]
    fn wildcard_root_precomputed_pattern_is_found_inside_a_sibling_symbol() {
        let (_, rest) = split(&["(_) @p"], "(identifier) @a");
        assert_eq!(bits(&rest, 1), 0b1);
    }

    #[test_log::test]
    fn predicates_are_handled_properly() {
        let _ = Query::new(
            "(identifier) (#EQ? \"a\")\n(identifier) (#EQ? \"a\")",
            java(),
        )
        .unwrap();
        let (precomp, rest) = split(&["(identifier) (#EQ? \"a\")"], "(identifier) (#EQ? \"a\")");
        assert_eq!(bits(&precomp, 0), 0b0);
        assert_eq!(bits(&rest, 2), 0b1);
        let (precomp, rest) = split(&["(_) (#EQ? \"a\")"], "(identifier) (#EQ? \"a\")");
        assert_eq!(bits(&precomp, 0), 0b0);
        assert_eq!(bits(&rest, 2), 0b1);
    }

    #[test_log::test]
    fn interleaved_predicates_are_handled_properly() {
        let (precomp, rest) = split(
            &["(identifier) (#EQ? \"a\")", "(identifier)"],
            "(identifier) (#EQ? \"a\")",
        );
        assert_eq!(bits(&precomp, 0), 0b0);
        assert_eq!(bits(&precomp, 2), 0b0);
        assert_eq!(bits(&rest, 3), 0b11);
        assert_eq!(rest.used_precomputed, 0b11);
    }

    #[test]
    fn precomputed_bits_follow_enabled_pattern_index_of_precomp() {
        // `pattern_map` is ordered by root symbol: `identifier` comes before `string_literal`
        // whatever the order of the sources.
        let (precomp, rest) = split(
            &["(string_literal)", "(identifier) (#EQ? \"a\")"],
            "(string_literal)\n(identifier) (#EQ? \"a\")",
        );
        // pattern ids: 0 (string_literal), 1 (identifier), 2 (predicate-only), then the query
        let pid = PatternId::new;
        assert_eq!(
            precomp.enabled_pattern_index(pid(1)),
            Some(MappedPatternId(0))
        );
        assert_eq!(
            precomp.enabled_pattern_index(pid(0)),
            Some(MappedPatternId(1))
        );
        assert_eq!(bits(&rest, 4), 0b01, "identifier, rank 0");
        assert_eq!(bits(&rest, 3), 0b10, "string_literal, rank 1");
    }

    #[test]
    fn precomputed_bits_are_ranks_not_pattern_ids() {
        // pattern ids: 0 and 1 (predicate-only) for the first source, 2 for the second
        let (precomp, rest) = split(
            &["(identifier) (#EQ? \"a\")", "(string_literal)"],
            "(string_literal)\n(identifier) (#EQ? \"a\")",
        );
        assert_eq!(precomp.used_precomputed, 0b11);
        // pattern ids: 3 (string_literal), 4 (identifier), 5 (predicate-only)
        assert_eq!(bits(&rest, 3), 0b10, "second precomputed source");
        assert_eq!(bits(&rest, 4), 0b01, "first precomputed source");
    }

    #[test]
    fn subpattern_use_is_recorded_as_a_bit_per_precomputed_pattern() {
        let (_, rest) = split(
            &["(identifier) @p"],
            "(string_literal) @b\n(class_declaration (identifier) @c)",
        );
        // pattern 0 is the precomputed one, 1 and 2 come from the query
        assert_eq!(bits(&rest, 1), 0b0, "string_literal has no identifier");
        assert_eq!(bits(&rest, 2), 0b1, "(identifier) contains it");
    }

    #[test]
    fn each_precomputed_pattern_gets_its_own_bit() {
        let (_, rest) = split(
            &["(identifier) @p", "(string_literal) @q"],
            "(class_declaration (identifier) @c)\n\
             (string_literal) @s\n\
             (method_declaration (identifier) @n (_) @b)",
        );
        assert_eq!(bits(&rest, 2), 0b01);
        assert_eq!(bits(&rest, 3), 0b10);
        assert_eq!(bits(&rest, 4), 0b01);
    }

    #[test]
    fn used_precomputed_is_the_intersection_over_remaining_patterns() {
        // every remaining pattern contains the precomputed one
        let (precomp, rest) = split(
            &["(identifier) @p"],
            "(class_declaration (identifier) @c)\n\
             (method_declaration (identifier) @n)",
        );
        assert_eq!(rest.used_precomputed, 0b1);
        assert_eq!(precomp.used_precomputed, 0b1);

        // one pattern without it is enough to clear the bit
        let (_, rest) = split(
            &["(identifier) @p"],
            "(class_declaration (identifier) @c)\n(string_literal) @s",
        );
        assert_eq!(rest.used_precomputed, 0);
    }

    #[test_log::test]
    fn fieldless_precomputed_pattern_is_found_inside_a_fielded_context() {
        let (_, rest) = split(&["(identifier)"], "(class_declaration (identifier))");
        assert_eq!(bits(&rest, 1), 0b1, "(identifier) contains it");

        let (_, rest) = split(
            &["(identifier) @p"],
            "(class_declaration name: (identifier) @c)",
        );
        assert_eq!(bits(&rest, 1), 0b1);
    }

    #[test]
    fn precomp_query_only_contains_the_precomputed_patterns() {
        let (precomp, rest) = split(
            &["(identifier) @p", "(string_literal) @q"],
            "(class_declaration name: (identifier) @c)",
        );
        assert_eq!(precomp.pattern_count(), 3);
        assert_eq!(precomp.enabled_pattern_count(), 2);
        assert_eq!(
            precomp.enabled_pattern_index(PatternId::new(0)),
            Some(MappedPatternId(0))
        );
        assert_eq!(
            precomp.enabled_pattern_index(PatternId::new(1)),
            Some(MappedPatternId(1))
        );
        assert_eq!(precomp.enabled_pattern_index(PatternId::new(2)), None);
        assert_eq!(precomp.used_precomputed, 0b11);

        assert_eq!(rest.pattern_count(), 3);
        assert_eq!(rest.enabled_pattern_count(), 1);
        assert_eq!(
            rest.enabled_pattern_index(PatternId::new(2)),
            Some(MappedPatternId(0))
        );
    }

    #[test_log::test]
    fn unrelated_precomputed_pattern_is_never_used() {
        let _ = Query::new(
            "(class_declaration name: (identifier) @c)\n(method_declaration) @p",
            java(),
        )
        .unwrap();
        let _ = Query::new(
            "(method_declaration) @p\n(class_declaration name: (identifier) @c)",
            java(),
        )
        .unwrap();
        let (_, rest) = split(
            &["(method_declaration) @p"],
            "(class_declaration name: (identifier) @c)",
        );
        // pattern 0 is the precomputed one, it is not part of `rest`
        assert_eq!(bits(&rest, 1), 0b0);
        assert_eq!(rest.used_precomputed, 0b0);
    }

    #[test]
    fn no_precomputed_pattern_is_the_same_as_the_plain_query() {
        let (precomp, rest) = split(&[], "(identifier) @a\n(string_literal) @b");
        assert_eq!(precomp.enabled_pattern_count(), 0);
        assert_eq!(precomp.used_precomputed, 0);
        assert_eq!(rest.enabled_pattern_count(), 2);
        assert_eq!(rest.used_precomputed, 0);
        assert_eq!(rest.pattern_count(), 2);
    }

    #[test_log::test]
    fn multi_step_precomputed_pattern_is_found_in_a_larger_pattern() {
        let (_, rest) = split(
            &["(class_declaration name: (identifier) @p)"],
            "(program (class_declaration name: (identifier) @c))",
        );
        assert_eq!(bits(&rest, 1), 0b1);
    }

    #[test]
    fn multi_step_precomputed_pattern_must_agree_on_fields() {
        let (_, rest) = split(
            &["(class_declaration name: (identifier) @p)"],
            "(program (class_declaration (identifier) @c))",
        );
        assert_eq!(
            bits(&rest, 1),
            0,
            "the field is missing, it is not included"
        );
    }

    #[test]
    fn captures_names_do_not_matter_for_inclusion() {
        let (_, rest) = split(
            &["(class_declaration name: (identifier) @x)"],
            "(class_declaration name: (identifier) @y)",
        );
        assert_eq!(bits(&rest, 1), 0b1);
    }

    fn precomputed_err(precomputeds: &[&str]) -> tree_sitter::QueryError {
        Query::with_precomputed("(identifier) @x", java(), precomputeds)
            .err()
            .unwrap()
    }

    #[test]
    fn precomputed_source_with_several_patterns_is_an_error() {
        let err = precomputed_err(&["(identifier) @p (string_literal) @q"]);
        assert_eq!(err.kind, tree_sitter::QueryErrorKind::Structure);
        assert!(err.message.contains("found 2"), "{}", err.message);
        assert_eq!((err.row, err.offset), (0, 0));
    }

    #[test]
    fn precomputed_source_without_pattern_is_an_error() {
        for empty in ["", "; only a comment", "  "] {
            let err = precomputed_err(&["(identifier) @a", empty, "(string_literal) @b"]);
            assert_eq!(
                err.kind,
                tree_sitter::QueryErrorKind::Structure,
                "{empty:?}"
            );
            assert!(err.message.contains("pattern 1"), "{}", err.message);
            assert!(err.message.contains("found 0"), "{}", err.message);
            assert_eq!(err.row, 1, "{empty:?}");
        }
    }

    #[test]
    fn precomputed_error_points_at_the_faulty_source() {
        let err = precomputed_err(&["(identifier) @a", "(string_literal) (identifier)"]);
        assert!(err.message.contains("pattern 1"), "{}", err.message);
        assert_eq!(err.offset, "(identifier) @a\n".len());
    }

    /// Copy of `hyperast_vcs_git::processors::java::SUB_QUERIES`.
    const PRODUCTION_SUB_QUERIES: &[&str] = &[
        "(method_invocation\n    (identifier) (#EQ? \"fail\")\n)",
        "(try_statement\n    (block)\n    (catch_clause)\n)",
        "(marker_annotation\n    name: (identifier) (#EQ? \"Test\")\n)",
        "(constructor_declaration)",
        "(class_declaration)",
        "(interface_declaration)",
        "(method_invocation\n        name: (identifier) (#EQ? \"sleep\")\n    )",
        "(marker_annotation\n        name: (identifier) (#EQ? \"Ignored\")\n    )",
        "(block\n        \"{\"\n        .\n        \"}\"\n    )",
        "(method_invocation\n        (identifier) (#EQ? \"assertEquals\")\n    )",
        "(method_invocation\n        (identifier) (#EQ? \"assertSame\")\n    )",
        "(method_invocation\n        (identifier) (#EQ? \"assertThat\")\n    )",
        "(program)",
    ];

    #[test]
    fn production_precomputed_patterns_are_accepted() {
        let (precomp, rest) = split(PRODUCTION_SUB_QUERIES, "(class_declaration) @c");
        assert_eq!(
            precomp.enabled_pattern_count(),
            PRODUCTION_SUB_QUERIES.len()
        );
        assert_eq!(rest.enabled_pattern_count(), 1);
    }

    #[test]
    fn precomputed_source_with_a_predicate_is_still_one_pattern() {
        let (precomp, _) = split(
            &["(identifier) (#EQ? \"a\")", "(string_literal)"],
            "(identifier)",
        );
        assert_eq!(precomp.enabled_pattern_count(), 2);
    }

    #[test]
    fn errors_of_the_query_are_forwarded() {
        let err = Query::with_precomputed("(not_a_node) @x", java(), &["(identifier) @p"][..])
            .err()
            .unwrap();
        assert_eq!(err.kind, tree_sitter::QueryErrorKind::NodeType);
        // same for an invalid precomputed pattern
        let err = Query::with_precomputed("(identifier) @x", java(), &["(identifier"][..])
            .err()
            .unwrap();
        assert_eq!(err.kind, tree_sitter::QueryErrorKind::Syntax);
    }

    #[track_caller]
    fn assert_invariants(q: &Query, ctx: &str) {
        if let Err(e) = q.check_invariants() {
            panic!("{ctx}: {e}\n{q:?}");
        }
    }

    #[test]
    fn with_precomputed_keeps_invariants() {
        for (pre, src) in [
            (
                &["(identifier) @p"][..],
                "(class_declaration (identifier) @c)",
            ),
            (&["(_) @p"], "(identifier) @a\n(_) @w"),
            (
                &["(_) @p", "(identifier) @q"],
                "(string_literal) @a\n(_) @w",
            ),
            (
                &["(identifier) @p", "(_) @q"],
                "(_) @w\n(string_literal) @a",
            ),
            (&["(identifier) (#EQ? \"a\")"], "(identifier) (#EQ? \"a\")"),
            (&["(_) (#EQ? \"a\")"], "(identifier) (#EQ? \"a\")\n(_)"),
            (&[], "(identifier) @a"),
        ] {
            let (precomp, rest) = Query::with_precomputed(src, java(), pre).unwrap();
            assert_invariants(&precomp, &format!("precomp {pre:?} {src:?}"));
            assert_invariants(&rest, &format!("rest {pre:?} {src:?}"));
        }
    }
}

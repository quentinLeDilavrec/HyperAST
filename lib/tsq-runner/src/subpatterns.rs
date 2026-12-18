use std::fmt::Debug;
use std::hash::Hash;
use std::hash::Hasher;
use std::ops::Index;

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
}

#[derive(Default, Debug, Clone)]
pub(crate) struct PrecomputedPatterns {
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
    const INTERM: u16 = 1; // TODO the other numbers do not always works, need some unit tests for a generic PrecomputedSlices
    pub(crate) fn add_precomputed_pattern(&mut self, query: &Query, patternid: PatternId) {
        // dbg!(patternid);
        let pattern = &query.patterns[patternid];
        let stepid = pattern.steps.offset;
        let endstepid = pattern.steps.offset + pattern.steps.length;
        assert!(query.steps.contains(endstepid));
        let hasher = IncHasher(std::hash::DefaultHasher::new(), 0);
        let mut stack = vec![(hasher, stepid)];
        loop {
            let Some((mut hasher, id)) = stack.pop() else {
                // dbg!(&self.intermediate_hashes);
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
                hash_single_step(query, id, false, false, &mut hasher.0);
                hasher.1 += 1;
                // dbg!(hasher.0.clone().finish());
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
        log::debug!("matching subpatts for stepid {}", stepid);
        let mut res = vec![];
        let hasher = IncHasher(std::hash::DefaultHasher::new(), 0);
        let mut stack = vec![(hasher, stepid)];
        loop {
            let Some((mut hasher, id)) = stack.pop() else {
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
                // dbg!(&hash);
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
                    hasher.1 += 1;
                    $f(query, id, $imm, $last, &mut hasher.0);
                    let mut id = id;
                    id.inc();
                    stack.push((hasher, id));
                };
            }
            hsh!();
            hash_single_step(query, id, false, false, &mut hasher.0);
            let mut id = id;
            id.inc();
            stack.push((hasher, id));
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
                let iter = self.map.iter().filter_map(|(h, p)| (k == *h).then_some(p));
                res.extend(iter);
                return;
            } else if id != stepid && step.depth <= query.steps[stepid].depth {
                // should stop to avoid matching more than expected
                let k = hasher.0.finish();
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
                    hash_single_step1(query, id, false, false, &mut hasher.0);
                    let mut id = id;
                    id.inc();
                    self.matches_aux(stepid, id, query, hasher, res);
                }
                if step.symbol != Symbol::END {
                    let mut hasher = hasher.div();
                    hash_single_step2(query, id, false, false, &mut hasher.0);
                    let mut id = id;
                    id.inc();
                    self.matches_aux(stepid, id, query, hasher, res);
                }
                if step.symbol != Symbol::END {
                    let mut hasher = hasher.div();
                    hash_single_step12(query, id, false, false, &mut hasher.0);
                    let mut id = id;
                    id.inc();
                    self.matches_aux(stepid, id, query, hasher, res);
                }
                if step.is_immediate() {
                    todo!()
                }
                hash_single_step(query, id, false, false, &mut hasher.0);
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
    hasher: &mut std::hash::DefaultHasher,
) {
    let step = &query.steps[stepid];
    step.is_dead_end().hash(hasher);
    if !imm { step.is_immediate() } else { false }.hash(hasher);
    step.is_pass_through().hash(hasher);
    if !last { step.is_last_child() } else { false }.hash(hasher);
    step.field().hash(hasher);
    step.normed_alternative_index(stepid).hash(hasher);
    step.supertype_symbol().hash(hasher);
    step.symbol.hash(hasher);
    step.immediate_pred().hash(hasher);
    step.is_named().hash(hasher);
}

// similar to `hash_single_step`, but ignore symbol
fn hash_single_step1(
    query: &Query,
    stepid: StepId,
    imm: bool,
    last: bool,
    hasher: &mut std::hash::DefaultHasher,
) {
    let step = &query.steps[stepid];
    step.is_dead_end().hash(hasher);
    if !imm { step.is_immediate() } else { false }.hash(hasher);
    step.is_pass_through().hash(hasher);
    if !last { step.is_last_child() } else { false }.hash(hasher);
    0u16.hash(hasher);
    step.normed_alternative_index(stepid).hash(hasher);
    step.supertype_symbol().hash(hasher);
    step.symbol.hash(hasher);
    step.immediate_pred().hash(hasher);
    step.is_named().hash(hasher);
}

// similar to `hash_single_step`, but ignores symbol
fn hash_single_step2(
    query: &Query,
    stepid: StepId,
    imm: bool,
    last: bool,
    hasher: &mut std::hash::DefaultHasher,
) {
    let step = &query.steps[stepid];
    step.is_dead_end().hash(hasher);
    if !imm { step.is_immediate() } else { false }.hash(hasher);
    step.is_pass_through().hash(hasher);
    if !last { step.is_last_child() } else { false }.hash(hasher);
    step.field().hash(hasher);
    step.normed_alternative_index(stepid).hash(hasher);
    step.supertype_symbol().hash(hasher);
    0u16.hash(hasher);
    step.immediate_pred().hash(hasher);
    true.hash(hasher);
}

// similar to `hash_single_step`, but ignores symbol and field
fn hash_single_step12(
    query: &Query,
    stepid: StepId,
    imm: bool,
    last: bool,
    hasher: &mut std::hash::DefaultHasher,
) {
    let step = &query.steps[stepid];
    step.is_dead_end().hash(hasher);
    if !imm { step.is_immediate() } else { false }.hash(hasher);
    step.is_pass_through().hash(hasher);
    if !last { step.is_last_child() } else { false }.hash(hasher);
    0u16.hash(hasher);
    step.normed_alternative_index(stepid).hash(hasher);
    step.supertype_symbol().hash(hasher);
    0u16.hash(hasher);
    step.immediate_pred().hash(hasher);
    true.hash(hasher);
}

pub(crate) fn find_precomputed_uses(query: &mut Query, precomputeds: impl ArrayStr) {
    query.used_precomputed = Precomps::MAX;
    for i in query
        .enabled_pattern_map
        .iter()
        .copied()
        .filter(|x| *x != u16::MAX)
        .skip(precomputeds.len())
    {
        let i = i as usize;
        log::trace!("[{}:{}:{}] {}", file!(), line!(), column!(), i);
        let patid = PatternId::new(i);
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
            for r in &res {
                let r = r.0.to_usize();
                assert!(r < 16);
                m_pat.precomputed |= 1 << r as Precomps;
            }
            log::debug!(
                "found subpatts [{:0>16b}] for pattern {}",
                m_pat.precomputed,
                i
            );
            query.used_precomputed &= m_pat.precomputed;
        }
    }
}

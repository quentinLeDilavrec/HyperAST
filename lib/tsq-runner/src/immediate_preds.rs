use super::indexed::PatternId;
use crate::QueryError;
use crate::QueryErrorKind;
use crate::indexed;
use crate::indexed::StepId;
use crate::pattern::QueryPattern;
use crate::predicate::ImmediateTextPredicate;
use crate::predicate::QueryPredicate;
use crate::predicate::QueryPredicateArg;
use crate::predicate_error;
use crate::step::StepOffset;

fn structure_error(message: &str) -> QueryError {
    QueryError {
        row: 0,
        column: 0,
        offset: 0,
        message: message.into(),
        kind: QueryErrorKind::Structure,
    }
}

/// Extracts the immediate predicates (`#EQ?`, `#NOT-EQ?`, `#MATCH?`) written in pattern `i`.
///
/// `other_predicates` are the `QueryPredicate` we extract from, in source order.
///
/// Each predicate is attached to the closest preceding step that is not itself a predicate,
/// the result is appended to `immediate_pred_steps` as `(step, index in immediate_predicates)`.
/// Equal predicates are deduplicated in `immediate_predicates`.
///
/// Note: The predicates of the pattern are found in the source through the `step_offsets`
/// that fall inside the byte range of the pattern.
#[allow(clippy::too_many_arguments)]
pub(crate) fn extract(
    i: usize,
    source: &str,
    patterns: &indexed::Patterns,
    step_offsets: &[StepOffset],
    other_predicates: &mut Vec<QueryPredicate>,
    row: usize,
    immediate_predicates: &mut ImmediatePredicates,
) -> Result<(), QueryError> {
    let source = comment_lines_removed(source);
    let found = search_imm_preds(i, &source, patterns, step_offsets);
    let mut res = Ok(()); // reassigned if an error occurs in retain
    let mut found_it = found.peekable();
    other_predicates.retain(|qp| {
        let Some((idx, op)) = found_it.peek().copied() else {
            return true; // do not extract
        };
        if qp.operator.as_ref() != format!("{op}?") {
            return true;
        }
        found_it.next();
        predicate_target_step(patterns, step_offsets[idx].step_index)
            .ok_or_else(|| structure_error("You cannot use a single predicate as a query"))
            .and_then(|target| immediate_predicates.push(target, row, op, &qp.args))
            .map_err(|e| res = Err(e))
            .is_err()
    });
    // check for remaining unmatched predicates
    if let Some((_, op)) = found_it.peek().copied() {
        return Err(predicate_error(
            row,
            format!("No predicate found for immediate predicate #{op}"),
        ));
    }
    res
}

fn search_imm_preds<'a>(
    i: usize,
    source: &'a str,
    patterns: &indexed::Patterns,
    step_offsets: &'a [StepOffset],
) -> impl Iterator<Item = (usize, &'a str)> + 'a {
    // preserve byte offsets...
    let pattern = &patterns[PatternId::new(i)];
    let range = pattern.start_byte..pattern.end_byte;
    // ...to enable simple regex matching without accidentally matching in comments
    let ops = ImmediatePredicates::OP.join("|");
    let re = format!("^[(]#({})[?]", ops);
    let re = regex::Regex::new(&re).unwrap();

    // occurrences, in source order, of immediate predicates in this pattern
    (step_offsets.iter().enumerate())
        .filter(move |(_, so)| range.contains(&so.byte_offset))
        .filter_map(move |(idx, so)| {
            let cap = re.captures(&source[so.byte_offset as usize..])?;
            Some((idx, cap.get(1).unwrap().as_str()))
        })
}

/// The immediate predicates (`#EQ?`, `#NOT-EQ?`, `#MATCH?`, `#ANY?`)
/// extracted from a query source, and the steps they must be attached to.
///
/// This is one of the three parts fed to `Query::from_parts`, along with
/// `CoreQuery` and `CorePredicates`. `from_parts` applies it by marking each
/// listed step with the index of its predicate in `predicates`.
#[derive(Debug)]
pub struct ImmediatePredicates {
    /// The deduplicated predicates, indexed by the second element of `steps`.
    pub predicates: Vec<ImmediateTextPredicate>,
    /// Steps of the query that must be marked to run an immediate predicate;
    /// each `(step, i)` means: attach `predicates[i]` to that step.
    pub steps: Vec<(StepId, usize)>,
}

impl ImmediatePredicates {
    const OP: &[&str] = &["EQ", "NOT-EQ", "MATCH", "ANY"];
    fn push(
        &mut self,
        target: StepId,
        row: usize,
        op: &str,
        args: &[QueryPredicateArg],
    ) -> Result<(), QueryError> {
        let value = make_predicate(row, op, args)?;

        // deduplicate predicate
        let value_idx = match self.predicates.iter().position(|x| x == &value) {
            Some(p) => p,
            None => {
                self.predicates.push(value);
                self.predicates.len() - 1
            }
        };
        self.steps.push((target, value_idx));
        Ok(())
    }

    pub(crate) fn extend(&mut self, immediate_preds: ImmediatePredicates, step_offset: StepId) {
        let mut imm_pred_map = Vec::with_capacity(immediate_preds.predicates.len());
        for pred in immediate_preds.predicates {
            let idx = match self.predicates.iter().position(|x| x == &pred) {
                Some(idx) => idx,
                None => {
                    self.predicates.push(pred);
                    self.predicates.len() - 1
                }
            };
            imm_pred_map.push(idx);
        }

        // The chunk's steps are appended at `step_offset`, so the
        // predicate attachments recorded for them shift along; `(step,
        // predicate)` pairs are applied to the merged steps by
        // `from_parts_impl`. This is also what attaches the predicates at
        // all: raw FFI steps never carry the `is_immediate_pred` flag.
        for (s, i) in immediate_preds.steps {
            self.steps.push((s + step_offset, imm_pred_map[i]));
        }
    }
}

pub(crate) fn make_predicate(
    row: usize,
    op: &str,
    args: &[QueryPredicateArg],
) -> Result<ImmediateTextPredicate, QueryError> {
    if args.len() != 1 {
        return Err(predicate_error(
            row,
            format!(
                "Expected exactly one argument for predicate #{op} but got {}",
                args.len()
            ),
        ));
    }
    let arg = match &args[0] {
        QueryPredicateArg::Capture(_) => {
            return Err(predicate_error(
                row,
                format!("Expected a string argument for predicate #{op} but got a capture"),
            ));
        }
        QueryPredicateArg::String(arg) => arg,
    };
    // TODO inject predicates logic
    let value = match op {
        "EQ" | "NOT-EQ" => ImmediateTextPredicate::EqString {
            str: arg.clone(),
            is_positive: op == "EQ",
        },
        "MATCH" => ImmediateTextPredicate::MatchString {
            re: regex::bytes::Regex::new(arg)
                .map_err(|_| predicate_error(row, format!("Invalid regex '{arg}'")))?,
        },
        _ => {
            return Err(predicate_error(
                row,
                format!("{op} predicate does not have a handler"),
            ));
        }
    };
    Ok(value)
}

/// Step a predicate applies to, given the `step_index` recorded for the predicate.
///
/// A predicate does not create a step, so its recorded index is the one of the step that follows it.
/// The target is thus the closest step before that is not the final `done` step of a pattern
/// (e.g. predicate-only patterns are made of a `done` step only).
fn predicate_target_step(patterns: &indexed::Patterns, step_index: StepId) -> Option<StepId> {
    // TODO do something simpler and more robust by looking at the steps
    let end_step = |p: &QueryPattern| u32::from(p.steps.offset.0) + u32::from(p.steps.length.0) - 1;
    let is_done_step = |s: StepId| patterns.iter().any(|p| end_step(p) == u32::from(s.0));
    (0..step_index.0)
        .rev()
        .find(|s| !is_done_step(StepId::new(*s)))
        .map(StepId::new)
}

/// Removes comment lines from the source code, replacing them with spaces to preserve byte offsets.
fn comment_lines_removed(src: &str) -> String {
    let r = src
        .split_inclusive("\n")
        .map(|line| {
            if line.starts_with(';') {
                if line.ends_with("\r\n") {
                    " ".repeat(line.len() - 2) + "\r\n"
                } else if line.ends_with("\n") {
                    " ".repeat(line.len() - 1) + "\n"
                } else {
                    " ".repeat(line.len())
                }
            } else {
                line.to_string()
            }
        })
        .collect::<String>();
    assert_eq!(r.len(), src.len());
    r
}

#[cfg(test)]
mod tests {
    use crate::indexed::MappedPatternId;
    use crate::predicate::ImmediateTextPredicate as P;
    use crate::{Query, QueryErrorKind, Symbol};

    use super::comment_lines_removed;

    fn query(src: &str) -> Query {
        Query::new(src, tree_sitter_java::language()).unwrap()
    }

    fn query_err(src: &str) -> crate::QueryError {
        Query::new(src, tree_sitter_java::language()).err().unwrap()
    }

    /// Number of non-final steps carrying an immediate predicate.
    fn steps_with_immediate_pred(q: &Query) -> usize {
        q.steps.iter().filter(|s| s.has_immediate_pred()).count()
    }

    #[test]
    fn comment_lines_are_blanked_with_same_length() {
        let src = "; (#EQ? \"a\")\r\n(identifier)\n; last";
        let r = comment_lines_removed(src);
        assert_eq!(r.len(), src.len());
        assert_eq!(
            r,
            format!("{}\r\n(identifier)\n{}", " ".repeat(12), " ".repeat(6))
        );
    }

    #[test]
    fn query_without_immediate_preds_has_none() {
        let q = query("(identifier) @a (string_literal) @b");
        assert!(q.immediate_predicates.is_empty());
        assert_eq!(steps_with_immediate_pred(&q), 0);
    }

    #[test]
    fn eq_applies_to_preceding_step() {
        let q = query("(identifier) (#EQ? \"a\")\n");
        assert_eq!(q.immediate_predicates.len(), 1);
        assert!(matches!(
            &q.immediate_predicates[0],
            P::EqString { str, is_positive: true } if &**str == "a"
        ));
        assert_eq!(steps_with_immediate_pred(&q), 1);
        let s = q.steps.iter().find(|s| s.has_immediate_pred()).unwrap();
        assert_eq!(s.symbol.symbol_name(&q), Some("identifier"));
    }

    #[test]
    fn not_eq_is_negative() {
        let q = query("(identifier) (#NOT-EQ? \"a\")\n");
        assert!(matches!(
            &q.immediate_predicates[0],
            P::EqString {
                is_positive: false,
                ..
            }
        ));
    }

    #[test]
    fn match_compiles_regex() {
        let q = query("(identifier) (#MATCH? \"^a+$\")\n");
        assert_eq!(q.immediate_predicates.len(), 1);
        match &q.immediate_predicates[0] {
            P::MatchString { re } => {
                assert!(re.is_match(b"aaa"));
                assert!(!re.is_match(b"b"));
            }
            _ => panic!(),
        }
    }

    #[test]
    fn identical_predicates_are_shared_between_steps() {
        let src = "(identifier) (#EQ? \"a\")\n(identifier) (#EQ? \"a\")\n";
        let q = query(src);
        assert_eq!(q.immediate_predicates.len(), 1);
        assert_eq!(steps_with_immediate_pred(&q), 2);
    }

    #[test]
    fn distinct_predicates_are_kept_separate() {
        let src =
            "(identifier) (#EQ? \"a\")\n(identifier) (#EQ? \"b\")\n(identifier) (#NOT-EQ? \"a\")\n";
        let q = query(src);
        assert_eq!(q.immediate_predicates.len(), 3);
        assert_eq!(steps_with_immediate_pred(&q), 3);
    }

    #[test]
    fn predicate_on_second_pattern_only() {
        let q = query("(string_literal)\n(identifier) (#EQ? \"a\")\n");
        assert_eq!(q.immediate_predicates.len(), 1);
        let s = q.steps.iter().find(|s| s.has_immediate_pred()).unwrap();
        assert_eq!(s.symbol.symbol_name(&q), Some("identifier"));
    }

    #[test]
    fn commented_predicate_is_ignored() {
        let q = query("; (#EQ? \"x\")\n(identifier) (#EQ? \"a\")\n");
        assert_eq!(q.immediate_predicates.len(), 1);
        assert!(matches!(
            &q.immediate_predicates[0],
            P::EqString { str, .. } if &**str == "a"
        ));
    }

    #[test]
    fn invalid_regex_is_an_error() {
        let err = query_err("(identifier) (#MATCH? \"(\")\n");
        assert!(err.message.contains("Invalid regex"), "{}", err.message);
    }

    #[test]
    fn lone_predicate_is_a_structure_error() {
        let err = query_err("(#EQ? \"a\")\n");
        assert_eq!(err.kind, QueryErrorKind::Structure);
    }

    // --- Layout of `pattern_map`, `patterns` and `enabled_pattern_map` ---
    //
    // tree-sitter parses a top-level predicate that follows a pattern as a *separate*
    // predicate-only pattern (a single `done` step). Such a pattern consumes a
    // `PatternId` but has no `pattern_map` entry and is disabled in `enabled_pattern_map`.

    const DISABLED: u16 = u16::MAX;

    fn enabled_pattern_map(q: &Query) -> Vec<u16> {
        q.enabled_pattern_map.iter().map(|e| e.0).collect()
    }

    /// `pattern_index` of each `pattern_map` entry.
    fn pattern_ids(q: &Query) -> Vec<usize> {
        q.pattern_map
            .iter()
            .map(|e| e.pattern_index.to_usize())
            .collect()
    }

    /// `step_index` of each `pattern_map` entry.
    fn root_steps(q: &Query) -> Vec<u16> {
        q.pattern_map.iter().map(|e| e.step_index.0).collect()
    }

    /// Indexes of the steps carrying an immediate predicate.
    fn imm_steps(q: &Query) -> Vec<usize> {
        (q.steps.iter().enumerate())
            .filter(|(_, s)| s.has_immediate_pred())
            .map(|(i, _)| i)
            .collect()
    }

    /// A step matching any node, as opposed to the final `done` step (both have `Symbol::END`).
    fn is_wildcard(s: &crate::step::QueryStep) -> bool {
        s.symbol == Symbol::WILDCARD_SYMBOL && !s.done()
    }

    #[test]
    fn predicate_only_patterns_take_an_id_but_no_pattern_map_entry() {
        let q = query("(identifier) (#EQ? \"a\")\n(identifier) (#EQ? \"a\")\n");
        assert_eq!(q.pattern_count(), 4);
        assert_eq!(q.patterns.len(), 4);
        assert_eq!(pattern_ids(&q), [0, 2]);
        assert_eq!(root_steps(&q), [0, 3]);
        assert_eq!(enabled_pattern_map(&q), [0, DISABLED, 1, DISABLED]);
        assert_eq!(q.enabled_pattern_count(), 2);
        assert_eq!(imm_steps(&q), [0, 3]);
    }

    #[test]
    fn predicate_only_pattern_after_plain_pattern() {
        let q = query("(identifier)\n(identifier) (#EQ? \"a\")\n");
        assert_eq!(pattern_ids(&q), [0, 1]);
        assert_eq!(root_steps(&q), [0, 2]);
        assert_eq!(enabled_pattern_map(&q), [0, 1, DISABLED]);
        assert_eq!(imm_steps(&q), [2]);
    }

    #[test]
    fn predicate_only_pattern_before_plain_pattern() {
        let q = query("(identifier) (#EQ? \"a\")\n(identifier)\n");
        assert_eq!(pattern_ids(&q), [0, 2]);
        assert_eq!(root_steps(&q), [0, 3]);
        assert_eq!(enabled_pattern_map(&q), [0, DISABLED, 1]);
        assert_eq!(
            imm_steps(&q),
            [0],
            "only the first identifier is constrained"
        );
    }

    #[test]
    fn pattern_map_is_ordered_by_root_symbol_not_by_pattern_id() {
        // `identifier` has a smaller symbol than `string_literal`
        let q = query("(identifier) (#EQ? \"a\")\n(string_literal)\n(identifier) (#EQ? \"b\")\n");
        assert_eq!(q.pattern_count(), 5);
        assert_eq!(pattern_ids(&q), [0, 3, 2]);
        assert_eq!(root_steps(&q), [0, 5, 3]);
        // `enabled_pattern_map[pid]` is the position of `pid` in `pattern_map`,
        // i.e. not the rank among enabled patterns in pattern order
        assert_eq!(enabled_pattern_map(&q), [0, DISABLED, 2, 1, DISABLED]);
        let pid = crate::PatternId::new;
        assert_eq!(q.enabled_pattern_index(pid(0)), Some(MappedPatternId(0)));
        assert_eq!(q.enabled_pattern_index(pid(1)), None);
        assert_eq!(q.enabled_pattern_index(pid(2)), Some(MappedPatternId(2)));
        assert_eq!(q.enabled_pattern_index(pid(3)), Some(MappedPatternId(1)));
        assert_eq!(q.enabled_pattern_index(pid(4)), None);
    }

    #[test]
    fn pattern_map_entries_point_at_the_first_step_of_their_pattern() {
        let src = "(string_literal)\n(identifier) (#EQ? \"a\")\n(_) (#EQ? \"a\")\n(_)\n";
        let q = query(src);
        for e in q.pattern_map.iter() {
            assert_eq!(e.step_index, q.patterns[e.pattern_index].steps.offset);
            assert!(!q.steps[e.step_index].done());
        }
    }

    #[test]
    fn each_pattern_range_ends_with_a_done_step() {
        let src = "(string_literal)\n(identifier) (#EQ? \"a\")\n(_) (#EQ? \"a\")\n(_)\n";
        let q = query(src);
        let mut next = 0;
        for i in 0..q.patterns.len() {
            let p = &q.patterns[crate::PatternId::new(i)];
            assert_eq!(p.steps.offset.0, next, "patterns must be contiguous");
            next += p.steps.length.0;
            let last = crate::indexed::StepId::new(next - 1);
            assert!(q.steps[last].done());
        }
        assert_eq!(next as usize, q.steps.iter().count());
    }

    #[test]
    fn two_predicates_after_a_pattern_make_two_predicate_only_patterns() {
        let q = query("(identifier) (#EQ? \"a\") (#EQ? \"b\")\n");
        assert_eq!(q.pattern_count(), 3);
        assert_eq!(pattern_ids(&q), [0]);
        assert_eq!(enabled_pattern_map(&q), [0, DISABLED, DISABLED]);
        // both end up on the only real step
        assert_eq!(q.immediate_predicates.len(), 2);
        assert_eq!(imm_steps(&q), [0]);
    }

    #[test]
    fn predicates_of_different_kinds_on_different_patterns() {
        let q = query("(identifier) (#EQ? \"a\")\n(identifier) (#MATCH? \"b\")\n");
        assert_eq!(pattern_ids(&q), [0, 2]);
        assert_eq!(q.immediate_predicates.len(), 2);
        assert!(matches!(&q.immediate_predicates[0], P::EqString { .. }));
        assert!(matches!(&q.immediate_predicates[1], P::MatchString { .. }));
        assert_eq!(imm_steps(&q), [0, 3]);
    }

    // --- Wildcards `(_)` ---

    #[test]
    fn wildcard_root_is_a_non_done_step_with_the_end_symbol() {
        let q = query("(_)\n(identifier)\n");
        assert!(is_wildcard(&q.steps[crate::indexed::StepId::new(0)]));
        assert!(q.steps[crate::indexed::StepId::new(1)].done());
        assert!(!is_wildcard(&q.steps[crate::indexed::StepId::new(2)]));
        assert_eq!(pattern_ids(&q), [0, 1]);
        assert_eq!(root_steps(&q), [0, 2]);
        assert!(imm_steps(&q).is_empty());
    }

    #[test]
    fn wildcard_root_with_predicate() {
        let q = query("(_) (#EQ? \"a\")\n");
        assert_eq!(q.pattern_count(), 2);
        assert_eq!(pattern_ids(&q), [0]);
        assert_eq!(enabled_pattern_map(&q), [0, DISABLED]);
        assert!(is_wildcard(&q.steps[crate::indexed::StepId::new(0)]));
        assert_eq!(imm_steps(&q), [0]);
        assert_eq!(q.immediate_predicates.len(), 1);
    }

    #[test]
    fn wildcard_and_identifier_roots_share_equal_predicates() {
        let q = query("(_) (#EQ? \"a\")\n(identifier) (#EQ? \"a\")\n");
        assert_eq!(pattern_ids(&q), [0, 2]);
        assert_eq!(root_steps(&q), [0, 3]);
        assert_eq!(enabled_pattern_map(&q), [0, DISABLED, 1, DISABLED]);
        assert_eq!(q.immediate_predicates.len(), 1);
        assert_eq!(imm_steps(&q), [0, 3]);
    }

    #[test]
    fn predicate_on_nested_wildcard() {
        let q = query("(method_declaration (_) (#EQ? \"b\") (identifier))\n");
        assert_eq!(q.pattern_count(), 1);
        assert_eq!(pattern_ids(&q), [0]);
        let steps = q.steps.iter().collect::<Vec<_>>();
        assert_eq!(steps.len(), 4);
        assert!(is_wildcard(steps[1]));
        assert_eq!(steps[1].depth, 1);
        assert_eq!(steps[2].symbol.symbol_name(&q), Some("identifier"));
        assert_eq!(imm_steps(&q), [1], "only the wildcard is constrained");
    }

    #[test]
    fn predicates_on_nested_identifier_and_wildcard() {
        let q = query("(method_declaration (identifier) (#EQ? \"a\") (_) (#EQ? \"b\"))\n");
        assert_eq!(q.pattern_count(), 1);
        assert_eq!(q.immediate_predicates.len(), 2);
        assert_eq!(imm_steps(&q), [1, 2]);
        assert!(is_wildcard(&q.steps[crate::indexed::StepId::new(2)]));
    }

    #[test]
    fn wildcard_root_patterns_are_listed_in_pattern_map() {
        let q = query("(identifier)\n(_)\n(string_literal)\n(_)\n");
        let wild = (q.pattern_map.iter())
            .filter(|e| is_wildcard(&q.steps[e.step_index]))
            .map(|e| e.pattern_index.to_usize())
            .collect::<Vec<_>>();
        assert_eq!(wild, [1, 3]);
        assert_eq!(q.wildcard_root_pattern_count(), 2);
        // tree-sitter's pattern_map is ordered by root symbol, wildcards first
        assert!(q.pattern_map.len() == 4);
        let first_non_wild = (q.pattern_map.iter())
            .position(|e| !is_wildcard(&q.steps[e.step_index]))
            .unwrap();
        assert_eq!(first_non_wild, 2);
    }

    #[test]
    fn wildcard_root_pattern_count_only_counts_enabled_wildcard_roots() {
        for src in [
            "(identifier) (#EQ? \"a\")\n",
            "(_) (#EQ? \"a\")\n",
            "(_) (#EQ? \"a\")\n(identifier) (#EQ? \"a\")\n",
            "(identifier) (#EQ? \"a\")\n(identifier)\n",
        ] {
            let q = query(src);
            let expected = (q.pattern_map.iter())
                .filter(|e| is_wildcard(&q.steps[e.step_index]))
                .count();
            assert_eq!(q.wildcard_root_pattern_count(), expected, "{src:?}");
            assert!(
                q.wildcard_root_pattern_count() <= q.enabled_pattern_count(),
                "{src:?}"
            );
        }
    }

    #[test]
    fn immediate_pred_after_general_predicate_applies_to_the_node() {
        let q = query("(identifier) @a (#eq? @a \"b\") (#EQ? \"x\")\n");
        assert_eq!(imm_steps(&q), [0]);
        assert_eq!(q.immediate_predicates.len(), 1);
    }

    #[test]
    fn mixed_immediate_predicates_in_one_pattern() {
        let q = query("(identifier) @a (#EQ? \"a\") (#MATCH? \"b\")\n");
        assert_eq!(q.immediate_predicates.len(), 2);
        assert!(matches!(&q.immediate_predicates[0], P::EqString { .. }));
        assert!(matches!(&q.immediate_predicates[1], P::MatchString { .. }));
        assert_eq!(imm_steps(&q), [0]);
    }

    // --- Errors instead of panics ---

    #[test]
    fn any_is_reported_as_unsupported() {
        let err = query_err("(identifier) (#ANY? \"b\")\n");
        assert_eq!(err.kind, QueryErrorKind::Predicate);
        assert!(err.message.contains("ANY"), "{}", err.message);
    }

    #[test]
    fn wrong_arity_is_an_error() {
        for src in [
            "(identifier) (#EQ?)\n",
            "(identifier) (#EQ? \"a\" \"b\")\n",
            "(identifier) @a (#MATCH? @a)\n",
        ] {
            let err = query_err(src);
            assert_eq!(err.kind, QueryErrorKind::Predicate, "{src:?}");
        }
    }

    #[test]
    fn lone_predicates_in_a_row_are_a_structure_error() {
        let err = query_err("(#EQ? \"a\") (#EQ? \"b\")\n");
        assert_eq!(err.kind, QueryErrorKind::Structure);
    }

    #[test]
    fn lone_predicate_after_a_pattern_in_a_comment_only_prefix() {
        let err = query_err("; (identifier)\n(#EQ? \"a\")\n");
        assert_eq!(err.kind, QueryErrorKind::Structure);
    }

    #[test]
    fn pattern_ranges_are_not_confused_by_predicate_text_in_strings() {
        let q = query("(string_literal) @s (#EQ? \"(#EQ? x\")\n(identifier) (#EQ? \"a\")\n");
        assert_eq!(q.immediate_predicates.len(), 2);
    }

    #[test]
    fn many_identical_patterns_with_a_predicate() {
        const N: usize = 100;
        let src = "(identifier) (#EQ? \"a\")\n".repeat(N);
        let ts_query = tree_sitter::Query::new(&tree_sitter_java::language(), &src).unwrap();
        assert_eq!(ts_query.pattern_count(), 2 * N);
        let query = query(&src);
        // every predicate is a pattern of its own, but only the others are enabled
        assert_eq!(query.patterns.len(), 2 * N);
        assert_eq!(query.pattern_count(), 2 * N);
        assert_eq!(query.pattern_map.len(), N);
        assert_eq!(query.enabled_pattern_count(), N);
        assert_eq!(
            pattern_ids(&query),
            (0..N).map(|i| 2 * i).collect::<Vec<_>>()
        );
        assert_eq!(
            query.enabled_pattern_index(query.pattern_map[MappedPatternId(0)].pattern_index),
            Some(MappedPatternId(0))
        );
        for (i, e) in query.enabled_pattern_map.iter().enumerate() {
            let expected = if i % 2 == 0 { (i / 2) as u16 } else { DISABLED };
            assert_eq!(e.to_usize(), expected as usize, "pattern {i}");
        }
        // all the predicates are equal, hence shared
        assert_eq!(query.immediate_predicates.len(), 1);
        // in combination to adding imm pred to every identifier in the textual query format
        let identifiers = (query.steps.iter())
            .filter(|s| !s.done() && s.symbol.symbol_name(&query) == Some("identifier"))
            .collect::<Vec<_>>();
        assert_eq!(identifiers.len(), N);
        assert!(identifiers.iter().all(|s| s.has_immediate_pred()));
        assert_eq!(steps_with_immediate_pred(&query), N);
    }
}

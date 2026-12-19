use super::indexed::StepId;
use crate::QueryError;
use crate::QueryErrorKind;
use crate::ffi_extra::QueryPattern;
use crate::ffi_extra::TSStepOffset;
use crate::predicate_error;

#[allow(clippy::too_many_arguments)]
pub(crate) fn compute_immediate_preds(
    i: usize,
    max_pattern_byte: usize,
    source: &str,
    patterns: &[QueryPattern],
    step_offsets: &[TSStepOffset],
    immediate_matches_calls: Vec<(&str, String)>,
    row: usize,
    immediate_predicates: &mut Vec<crate::predicate::ImmediateTextPredicate>,
    immediate_pred_steps: &mut Vec<(StepId, usize)>,
) -> Result<(), QueryError> {
    let start_byte = patterns[i].start_byte as usize;
    let comment_line_removed = &comment_lines_removed(source);
    let re = regex::Regex::new("[(]#(EQ|NOT-EQ|MATCH|ANY)[?]").unwrap();
    let haystack = &comment_line_removed[start_byte..max_pattern_byte];
    let glob_caps = re.find_iter(haystack);
    let glob_caps_count = glob_caps.count();
    assert_eq!(immediate_matches_calls.len(), glob_caps_count); // Not compatible with comments
    let step_id = {
        let mut i = i;
        let mut step_id = patterns[i].steps.offset;
        while patterns[i].steps.length == 1 {
            if step_id == 0 {
                return Err(QueryError {
                    row: 0,
                    column: 0,
                    offset: 0,
                    message: "Predicates have to be applied on something".into(),
                    kind: QueryErrorKind::Structure,
                });
            }
            step_id -= 1;
            assert_ne!(i, 0);
            i -= 1;
        }
        step_id
    };
    let limit_step_id = {
        let slice = &patterns[i].steps;
        let mut limit_step_id = slice.offset + slice.length;
        let mut i = i + 1;
        while i < patterns.len() {
            let length = patterns[i].steps.length;
            assert_eq!(limit_step_id, patterns[i].steps.offset);
            limit_step_id += length;
            if length > 1 {
                break;
            }
            i += 1;
        }
        limit_step_id as usize
    };
    let mut stp_id = 0;
    while stp_id < step_offsets.len() && (step_offsets[stp_id].step_index as u32) < step_id {
        stp_id += 1;
    }
    assert_eq!(glob_caps_count, immediate_matches_calls.len(), "{}", i);
    let re = regex::Regex::new("^[(]#(EQ|NOT-EQ|MATCH|ANY)[?]").unwrap();
    let mut matched_count = 0;
    while stp_id < step_offsets.len()
        && (step_offsets[stp_id].step_index as usize) < limit_step_id
        && matched_count < immediate_matches_calls.len()
    {
        let so = &step_offsets[stp_id];
        let haystack = &comment_line_removed[so.byte_offset as usize..];
        let cap = re.captures(haystack);
        if let Some(cap) = &cap {
            let op = cap.get(1).unwrap().as_str();
            if stp_id == 0 {
                return Err(QueryError {
                    row: 0,
                    column: 0,
                    offset: 0,
                    message: "You cannot use a single predicate as a query".into(),
                    kind: QueryErrorKind::Structure,
                });
            }
            let so2 = &step_offsets[stp_id - 1];
            assert_eq!(
                immediate_matches_calls[matched_count].0,
                &format!("{}?", op)
            );
            let value = if op == "EQ" || op == "NOT-EQ" {
                crate::predicate::ImmediateTextPredicate::EqString {
                    str: immediate_matches_calls[matched_count].1.clone().into(),
                    is_positive: op == "EQ",
                }
            } else if op == "MATCH" {
                let regex = &immediate_matches_calls[matched_count].1;
                crate::predicate::ImmediateTextPredicate::MatchString {
                    re: regex::bytes::Regex::new(regex)
                        .map_err(|_| predicate_error(row, format!("Invalid regex '{regex}'")))?,
                }
            } else {
                todo!("{}", op)
            };
            if let Some(i) = immediate_predicates.iter().position(|x| x == &value) {
                immediate_pred_steps.push((StepId::new(so2.step_index), i));
            } else {
                immediate_pred_steps
                    .push((StepId::new(so2.step_index), immediate_predicates.len()));
                immediate_predicates.push(value);
            }
            matched_count += 1;
        }
        stp_id += 1;
    }
    Ok(())
}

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

    #[test_log::test]
    #[ignore]
    fn test_immediate_preds() {
        // TODO make a bigger query with many steps
        // TODO each pattern should be identical excl. `alternative_index`
        let q = |s: &str| format!("(identifier) (#EQ? \"{}\")\n", s);
        let ts_query =
            tree_sitter::Query::new(&tree_sitter_java::language(), &q("a").repeat(100)).unwrap();
        assert_eq!(ts_query.pattern_count(), 200);
        let query = Query::new(&q("a").repeat(100), tree_sitter_java::language()).unwrap();
        println!("{}", query);
        dbg!(&query.pattern_map[0]);
        dbg!(&query.pattern_map[1]);
        assert_eq!(query.pattern_map.len(), 200);
        assert_eq!(query.patterns.len(), 200);
        assert_eq!(query.pattern_count(), 200);
        assert_eq!(query.enabled_pattern_count(), 100);
        dbg!(query.pattern_map[0].pattern_index);
        assert_eq!(
            query.enabled_pattern_index(query.pattern_map[0].pattern_index),
            Some(0)
        );
        for s in query.steps.iter() {
            if s.done() {
                continue;
            }
            if s.symbol == Symbol::END {
                continue;
            }
            dbg!(s);
            if s.symbol.symbol_name(&query) == Some("identifier") {
                // in combination to adding imm pred to every identifier in the textual query format
                assert!(s.has_immediate_pred());
            }
        }
    }
}

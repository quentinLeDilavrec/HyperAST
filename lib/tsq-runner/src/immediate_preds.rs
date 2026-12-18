use super::indexed::StepId;
use crate::QueryError;
use crate::QueryErrorKind;
use crate::predicate_error;

#[allow(clippy::too_many_arguments)]
pub(crate) fn compute_immediate_preds(
    i: usize,
    max_pattern_byte: usize,
    source: &str,
    query: *mut crate::ffi_extra::TSQuery,
    immediate_matches_calls: Vec<(&str, String)>,
    row: usize,
    immediate_predicates: &mut Vec<crate::predicate::ImmediateTextPredicate>,
    immediate_pred_steps: &mut Vec<(StepId, usize)>,
    pattern_count: usize,
) -> Result<(), QueryError> {
    let start_byte = unsafe { &(*query).patterns }[i].start_byte as usize;
    let comment_line_removed = &comment_lines_removed(source);
    let re = regex::Regex::new("[(]#(EQ|NOT-EQ|MATCH|ANY)[?]").unwrap();
    let haystack = &comment_line_removed[start_byte..max_pattern_byte];
    let glob_caps = re.find_iter(haystack);
    let glob_caps_count = glob_caps.count();
    assert_eq!(immediate_matches_calls.len(), glob_caps_count); // Not compatible with comments
    let step_id = {
        let mut i = i;
        let mut step_id = unsafe { &(*query).patterns }[i].steps.offset;
        while unsafe { &(*query).patterns }[i].steps.length == 1 {
            // dbg!(&immediate_matches_calls);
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
        let slice = &unsafe { &(*query).patterns }[i].steps;
        // dbg!(&slice);
        let mut limit_step_id = slice.offset + slice.length;
        let mut i = i + 1;
        while i < unsafe { (*query).patterns.len() } {
            let length = unsafe { &(*query).patterns }[i].steps.length;
            assert_eq!(limit_step_id, unsafe { &(*query).patterns }[i].steps.offset);
            limit_step_id += length;
            if length > 1 {
                break;
            }
            i += 1;
        }
        limit_step_id as usize
    };
    // if pattern_count > 10 && i > 30 {
    //     dbg!(&glob_caps.count());
    //     panic!()
    // }
    let step_offsets = &unsafe { &(*query).step_offsets }[..];
    let mut stp_id = 0;
    loop {
        if (step_offsets[stp_id].step_index as u32) < step_id {
            stp_id += 1;
        } else {
            break;
        }
    }
    // dbg!(limit_step_id);
    assert_eq!(glob_caps_count, immediate_matches_calls.len(), "{}", i);
    // dbg!(&step_offsets[stp_id..]);
    // dbg!(
    //     step_offsets[stp_id].step_index,
    //     immediate_matches_calls.len()
    // );
    let re = regex::Regex::new("^[(]#(EQ|NOT-EQ|MATCH|ANY)[?]").unwrap();
    let mut aaa = 0;
    while stp_id < step_offsets.len()
        && (step_offsets[stp_id].step_index as usize) < limit_step_id
        && aaa < immediate_matches_calls.len()
    {
        // dbg!(stp_id);
        let stpid = stp_id;
        let so = &step_offsets[stpid];
        // dbg!(so.step_index as usize, stpid);
        // assert_eq!(so.step_index as usize, step_id);
        let haystack = &comment_line_removed[so.byte_offset as usize..];
        // if pattern_count > 10 {
        //     dbg!(stpid, so.step_index, &haystack[..10]);
        // }
        let cap = re.captures(haystack);
        if let Some(cap) = &cap {
            // source[so.byte_offset as usize..].starts_with("(#EQ?")
            let op = cap.get(1).unwrap().as_str();
            // dbg!(op, so.byte_offset);
            let so2 = if stpid + 1 < step_offsets.len() {
                let x = step_offsets[stpid + 1].byte_offset;
                x as usize
            } else {
                max_pattern_byte
            };
            let mut quoted = false;
            let mut escaped = false;
            let mut j = so.byte_offset as usize + 1;
            for (i, c) in source[so.byte_offset as usize + 1..so2].char_indices() {
                if quoted {
                    if escaped {
                        escaped = false
                    } else if c == '"' {
                        quoted = false
                    } else if c == '\\' {
                        escaped = true
                    }
                } else if c == ')' {
                    j += i + 1;
                    break;
                } else if c == '\"' {
                    quoted = true
                }
            }
            let _ = j;
            if stpid == 0 {
                return Err(QueryError {
                    row: 0,
                    column: 0,
                    offset: 0,
                    message: "You cannot use a single predicate as a query".into(),
                    kind: QueryErrorKind::Structure,
                });
            }
            let so2 = &step_offsets[stpid - 1];
            let s = &unsafe { &(*query).steps }[so2.step_index as usize];
            assert_eq!(immediate_matches_calls[aaa].0, &format!("{}?", op));
            let value = if op == "EQ" || op == "NOT-EQ" {
                // dbg!(immediate_matches_calls[aaa].1.clone());
                crate::predicate::ImmediateTextPredicate::EqString {
                    is_named: s.is_named(),
                    str: immediate_matches_calls[aaa].1.clone().into(),
                    is_positive: op == "EQ",
                }
            } else if op == "MATCH" {
                let regex = &immediate_matches_calls[aaa].1;
                if s.is_named() {
                    crate::predicate::ImmediateTextPredicate::MatchString {
                        re: regex::bytes::Regex::new(regex).map_err(|_| {
                            predicate_error(row, format!("Invalid regex '{regex}'"))
                        })?,
                    }
                } else {
                    crate::predicate::ImmediateTextPredicate::MatchStringUnamed {
                        re: regex::bytes::Regex::new(regex).map_err(|_| {
                            predicate_error(row, format!("Invalid regex '{regex}'"))
                        })?,
                    }
                }
            } else {
                todo!("{}", op)
            };
            let _sym = symbol_name(unsafe { &(*query).language }, s.symbol);
            // if pattern_count > 10 {
            //     dbg!(sym, so2.step_index);
            // }
            // if pattern_count > 10 && s.symbol != 0 && sym != Some("identifier") {
            //     dbg!(sym);
            //     panic!()
            // }
            if let Some(i) = immediate_predicates.iter().position(|x| x == &value) {
                immediate_pred_steps.push((StepId::new(so2.step_index), i));
            } else {
                immediate_pred_steps
                    .push((StepId::new(so2.step_index), immediate_predicates.len()));
                immediate_predicates.push(value);
            }
            aaa += 1;
        } else if pattern_count > 10 {
            // dbg!(cap, &haystack[..10]);
            // let s = &unsafe { &(*query).steps }[step_id as usize];
            // let sym = symbol_name(unsafe { &(*query).language }, s.symbol);
            // if s.symbol != 0 && sym == Some("identifier") {
            //     dbg!(i, sym);
            //     panic!()
            // }
        }
        stp_id += 1;
    }
    pub(crate) fn symbol_name(
        lang: &*const tree_sitter::ffi::TSLanguage,
        symbol: tree_sitter::ffi::TSSymbol,
    ) -> Option<&str> {
        let ptr = unsafe { tree_sitter::ffi::ts_language_symbol_name(*lang, symbol) };
        if !ptr.is_null() {
            Some(unsafe { std::ffi::CStr::from_ptr(ptr) }.to_str().unwrap())
        } else {
            None
        }
    }
    // dbg!(step_id, step_offsets);
    // assert_eq!(aaa, immediate_matches_calls.len(), "{}", i);
    // assert_eq!(glob_caps_count, aaa);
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
    use crate::{Query, Symbol};

    #[test]
    fn test_immediate_preds() {
        // TODO make a bigger query with many steps
        // TODO each pattern should be identica excl. `alternative_index`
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

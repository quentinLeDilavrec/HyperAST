//! `Query::from_parts` must accept the three part structs (`CoreQuery`,
//! `CorePredicates`, `ImmediatePredicates`) assembled by hand, without going
//! through tree-sitter's own query compiler, and produce a query equivalent to
//! `Query::new`'s.
//!
//! The parts below were produced by compiling
//!
//! ```text
//! ((identifier) @x (#eq? @x "one"))
//! (class_declaration name: (identifier) @x?)
//! ((identifier) @x (#EQ? "three"))
//! ```
//!
//! with `Query::new` and printing the resulting `CoreQuery`/`CorePredicates`/
//! `ImmediatePredicates` (a temporary in-crate test did the printing; the
//! private-tuple constructors of the `Debug` output were rewritten to the
//! public ones, and the language pointer to an owned `ts_language_copy`
//! reference).

use tsq_runner::from_parts_prelude::{
    CorePredicates, CoreQuery, ImmediatePredicates, NegatedFields, PatternEntry, PatternMap,
    Patterns, QueryPattern, QueryStep, StepId, StepOffset, Steps,
};
use tsq_runner::predicate::{ImmediateTextPredicate, PerPattern};
use tsq_runner::{
    CaptureId, CaptureQuantifier, Language, MappedPatternId, PatternId, Query, QueryErrorKind,
    Slice, Symbol, TextPredicateCapture, default_impls,
};

fn java() -> Language {
    tree_sitter_java::language()
}

/// Parses `source` and runs `q` over the tree, returning the sorted list of
/// `(pattern_index, capture_index, capture_text)` for every capture of every match.
fn match_captures(q: &Query, source: &str) -> Vec<(usize, usize, String)> {
    let text = source.as_bytes();
    let mut parser = tree_sitter::Parser::new();
    parser.set_language(&tree_sitter_java::language()).unwrap();
    let tree = parser.parse(text, None).unwrap();
    let mut res = vec![];
    for m in q.matches(default_impls::TreeCursor::new(text, tree.walk())) {
        for c in m.captures.iter() {
            res.push((
                m.pattern_index.to_usize(),
                c.index.to_usize(),
                c.node.utf8_text(text).unwrap().to_string(),
            ));
        }
    }
    res.sort();
    res
}

fn no_captures() -> [CaptureId; 3] {
    [CaptureId::NONE, CaptureId::NONE, CaptureId::NONE]
}
fn one_capture(cid: u32) -> [CaptureId; 3] {
    [CaptureId::from(cid), CaptureId::NONE, CaptureId::NONE]
}

fn done_step() -> QueryStep {
    QueryStep {
        symbol: Symbol::from_u16(0),
        supertype_symbol: Symbol::from_u16(0),
        field: 0,
        capture_ids: no_captures(),
        depth: 65535,
        alternative_index: StepId::NONE,
        negated_field_list_id: 0,
        bit_field: 384,
    }
}

/// The three parts of the `Query::new`-equivalent query described in the
/// module docs: 3 patterns sharing `@x` (a `#eq?` text predicate on pattern 0,
/// a `?` quantifier on pattern 1, an `#EQ?` immediate predicate on pattern 2).
fn parts() -> (CoreQuery, CorePredicates, ImmediatePredicates) {
    let steps = Steps(vec![
        QueryStep {
            symbol: Symbol::from_u16(1),
            supertype_symbol: Symbol::from_u16(0),
            field: 0,
            capture_ids: one_capture(0),
            depth: 0,
            alternative_index: StepId::NONE,
            negated_field_list_id: 0,
            bit_field: 0b1000000,
        },
        done_step(),
        QueryStep {
            symbol: Symbol::from_u16(236),
            supertype_symbol: Symbol::from_u16(0),
            field: 0,
            capture_ids: no_captures(),
            depth: 0,
            alternative_index: StepId::NONE,
            negated_field_list_id: 0,
            bit_field: 0b1000000,
        },
        QueryStep {
            symbol: Symbol::from_u16(1),
            supertype_symbol: Symbol::from_u16(0),
            field: 20,
            capture_ids: one_capture(0),
            depth: 1,
            alternative_index: StepId::new(4),
            negated_field_list_id: 0,
            bit_field: 0b10111000000,
        },
        done_step(),
        QueryStep {
            symbol: Symbol::from_u16(1),
            supertype_symbol: Symbol::from_u16(0),
            field: 0,
            capture_ids: one_capture(0),
            depth: 0,
            alternative_index: StepId::NONE,
            negated_field_list_id: 0,
            bit_field: 0b1000000,
        },
        done_step(),
    ]);

    let pattern_map = PatternMap(vec![
        PatternEntry {
            step_index: StepId::new(0),
            pattern_index: PatternId::new(0),
            is_rooted: true,
            precomputed: 0,
        },
        PatternEntry {
            step_index: StepId::new(5),
            pattern_index: PatternId::new(2),
            is_rooted: true,
            precomputed: 0,
        },
        PatternEntry {
            step_index: StepId::new(2),
            pattern_index: PatternId::new(1),
            is_rooted: true,
            precomputed: 0,
        },
    ]);

    let patterns = Patterns(vec![
        QueryPattern {
            steps: Slice::new(StepId::new(0), StepId::new(2)),
            start_byte: 0,
            end_byte: 34,
            is_non_local: false,
        },
        QueryPattern {
            steps: Slice::new(StepId::new(2), StepId::new(3)),
            start_byte: 34,
            end_byte: 77,
            is_non_local: false,
        },
        QueryPattern {
            steps: Slice::new(StepId::new(5), StepId::new(2)),
            start_byte: 77,
            end_byte: 109,
            is_non_local: false,
        },
    ]);

    fn step_offset(byte_offset: u32, step_index: StepId) -> StepOffset {
        StepOffset {
            byte_offset,
            step_index,
        }
    }
    let step_offsets = vec![
        step_offset(0, StepId::new(0)),
        step_offset(17, StepId::new(1)),
        step_offset(34, StepId::new(2)),
        step_offset(53, StepId::new(3)),
        step_offset(77, StepId::new(5)),
        step_offset(94, StepId::new(6)),
    ];

    let core = CoreQuery {
        steps,
        pattern_map,
        patterns,
        step_offsets,
        negated_fields: NegatedFields(vec![0]),
        // Owned reference: `CoreQuery` (and then `Query`) release it with
        // `ts_language_delete` when dropped.
        language: java(),
        wildcard_root_pattern_count: MappedPatternId::new(0),
    };

    let core_predicates = CorePredicates {
        capture_names: vec!["x".into()],
        capture_quantifiers_vec: vec![
            vec![CaptureQuantifier::One],
            vec![CaptureQuantifier::ZeroOrOne],
            vec![CaptureQuantifier::One],
        ],
        text_predicates: PerPattern::from_vec(vec![
            vec![TextPredicateCapture::EqString(
                CaptureId::from(0),
                "one".into(),
                true,
                true,
            )],
            vec![],
            vec![],
        ]),
        property_predicates: PerPattern::from_vec(vec![vec![], vec![], vec![]]),
        property_settings: PerPattern::from_vec(vec![vec![], vec![], vec![]]),
        general_predicates: PerPattern::from_vec(vec![vec![], vec![], vec![]]),
    };

    let immediate_predicates = ImmediatePredicates {
        predicates: vec![ImmediateTextPredicate::EqString {
            str: "three".into(),
            is_positive: true,
        }],
        steps: vec![(StepId::new(5), 0)],
    };

    (core, core_predicates, immediate_predicates)
}

/// Hand-written parts must assemble into a query equivalent to `Query::new`'s:
/// same patterns, same shared capture with its quantifiers, and the same
/// matches, including the text and immediate predicates.
#[test]
fn from_parts_roundtrip_matches_new() {
    let src = "((identifier) @x (#eq? @x \"one\"))\n\
               (class_declaration name: (identifier) @x?)\n\
               ((identifier) @x (#EQ? \"three\"))";
    let (core, core_predicates, immediate_predicates) = parts();
    let q = Query::from_parts(core, core_predicates, immediate_predicates).unwrap();
    let r = Query::new(src, java()).unwrap();

    // Same global shape as `Query::new`.
    assert_eq!(q.pattern_count(), r.pattern_count());
    assert_eq!(q.pattern_count(), 3);
    assert_eq!(q.enabled_pattern_count(), r.enabled_pattern_count());
    assert_eq!(q.get_each_pat_start_byte(), r.get_each_pat_start_byte());
    assert_eq!(q.get_each_pat_start_byte(), vec![0, 34, 77]);

    // The capture is shared across patterns, with its quantifiers.
    assert_eq!(q.capture_index_for_name("x"), Some(CaptureId::from(0)));
    assert_eq!(
        q.quants(CaptureId::from(0)).collect::<Vec<_>>(),
        r.quants(CaptureId::from(0)).collect::<Vec<_>>()
    );
    // `@x?` in pattern 1 is optional: only patterns 0 and 2 guarantee it.
    assert_eq!(
        q.quants(CaptureId::from(0)).collect::<Vec<_>>(),
        vec![PatternId::new(0), PatternId::new(2)]
    );

    // And it must actually run: same matches, in the same patterns.
    let code = "class C { int y; } // no identifier named \"three\"";
    assert_eq!(match_captures(&q, code), match_captures(&r, code));
    // `y` matches pattern 2's `(identifier) @x` but fails its `#EQ?`;
    // `C` matches the rooted class name pattern.
    assert_eq!(
        match_captures(&q, "class C { int y; }"),
        vec![(1, 0, "C".into())]
    );
}

/// An immediate predicate attached to a step that does not exist must be
/// rejected with a structure error, not panic.
#[test]
fn from_parts_rejects_immediate_predicate_on_missing_step() {
    let (core, core_predicates, mut immediate_predicates) = parts();
    immediate_predicates.steps = vec![(StepId::new(99), 0)];
    let err = Query::from_parts(core, core_predicates, immediate_predicates).unwrap_err();
    assert_eq!(err.kind, QueryErrorKind::Structure);
}

/// A quantifier row that does not have one entry per capture must be rejected
/// with a structure error, not panic.
#[test]
fn from_parts_rejects_bad_quantifier_row_length() {
    let (core, mut core_predicates, immediate_predicates) = parts();
    core_predicates.capture_quantifiers_vec[0].push(CaptureQuantifier::One);
    let err = Query::from_parts(core, core_predicates, immediate_predicates).unwrap_err();
    assert_eq!(err.kind, QueryErrorKind::Structure);
}

/// A `pattern_map` entry pointing at a non-matching (done) step must be
/// rejected with a structure error, not panic.
#[test]
fn from_parts_rejects_pattern_map_entry_on_done_step() {
    let (mut core, core_predicates, immediate_predicates) = parts();
    core.pattern_map.0[0].step_index = StepId::new(1); // step 1 is the done marker of pattern 0
    let err = Query::from_parts(core, core_predicates, immediate_predicates).unwrap_err();
    assert_eq!(err.kind, QueryErrorKind::Structure);
}

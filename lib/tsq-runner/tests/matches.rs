use tsq_runner::{Query, default_impls};

fn java() -> tsq_runner::Language {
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

/// Splits `n` identical `(identifier) @cap` patterns into sources of `chunk`
/// patterns each. All the chunks share the capture name `cap`.
fn shared_identifier_chunks(n: usize, chunk: usize) -> Vec<String> {
    let mut chunks = vec![];
    let mut done = 0;
    while done < n {
        let len = chunk.min(n - done);
        chunks.push("(identifier) @cap\n".repeat(len));
        done += len;
    }
    chunks
}

#[test]
fn big_matches_captures_from_all_sources_in_one_tree() {
    let a = "(identifier) @a";
    let b = "(string_literal) @b";
    let q = Query::big([a, b].into_iter(), java()).unwrap();
    let source = r#"class A { int x = 42; String s = "hi"; }"#;
    // identifiers: A, x, s (`int`/`String` are type nodes), one string literal
    assert_eq!(
        match_captures(&q, source),
        vec![
            (0, 0, "A".into()),
            (0, 0, "s".into()),
            (0, 0, "x".into()),
            (1, 1, "\"hi\"".into()),
        ]
    );
    // merging sources must behave like compiling the concatenated query
    let reference = Query::new(&format!("{a}\n{b}"), java()).unwrap();
    assert_eq!(
        match_captures(&q, source),
        match_captures(&reference, source)
    );
}

#[test]
fn big_matches_text_predicates_end_to_end() {
    let a = r#"((identifier) @x (#eq? @x "foo"))"#;
    let b = r#"((identifier) @x (#match? @x "^b"))"#;
    let q = Query::big([a, b].into_iter(), java()).unwrap();
    let source = "class T { int foo; int bar; int qux; }";
    // `foo` only passes pattern 0's eq?, `bar` only pattern 1's match?
    assert_eq!(
        match_captures(&q, source),
        vec![(0, 0, "foo".into()), (1, 0, "bar".into())]
    );
    let reference = Query::new(&format!("{a}\n{b}"), java()).unwrap();
    assert_eq!(
        match_captures(&q, source),
        match_captures(&reference, source)
    );
}

#[test]
fn big_matches_multiple_patterns_per_source() {
    // Several patterns per source, with the capture name `a` reused across
    // sources: merging must remap capture ids, pattern ids, and start bytes.
    let c0 = "(identifier) @a\n(string_literal) @s";
    let c1 = "(class_declaration) @c";
    let c2 = "(field_declaration) @a\n(decimal_integer_literal) @d";
    let q = Query::big([c0, c1, c2].into_iter(), java()).unwrap();

    let source = r#"class A { int x = 42; String s = "hi"; }"#;
    // pattern 0 `(identifier) @a`: A, x, s; pattern 1 `(string_literal) @s`: "hi";
    // pattern 2 `(class_declaration) @c`: the whole class;
    // pattern 3 `(field_declaration) @a` (reuses capture `a`): the two fields;
    // pattern 4 `(decimal_integer_literal) @d`: 42.
    let expected = vec![
        (0, 0, "A".into()),
        (0, 0, "s".into()),
        (0, 0, "x".into()),
        (1, 1, "\"hi\"".into()),
        (2, 2, source.into()),
        (3, 0, "String s = \"hi\";".into()),
        (3, 0, "int x = 42;".into()),
        (4, 3, "42".into()),
    ];
    assert_eq!(match_captures(&q, source), expected);

    // merging sources must behave like compiling the concatenated query
    let reference = Query::new(&format!("{c0}\n{c1}\n{c2}"), java()).unwrap();
    assert_eq!(
        match_captures(&q, source),
        match_captures(&reference, source)
    );

    // pattern start bytes are relative to the concatenated sources, in order
    let joined = format!("{c0}{c1}{c2}");
    let expected_bytes = [
        "(identifier) @a",
        "(string_literal) @s",
        "(class_declaration) @c",
        "(field_declaration) @a",
        "(decimal_integer_literal) @d",
    ]
    .iter()
    .map(|p| joined.find(p).unwrap())
    .collect::<Vec<_>>();
    assert_eq!(q.get_each_pat_start_byte(), expected_bytes);
}

#[test]
fn big_matches_negated_fields_end_to_end() {
    // Both chunks use a single negated field (`!body` / `!object`). The two
    // lists sit at the same internal offset in their own compiled arrays, so
    // this exercises the id remap performed when merging chunks: without it,
    // the second chunk's steps would alias the first chunk's list.
    let a = "(method_declaration !body) @no_body";
    let b = "(method_invocation !object) @plain_call";
    let q = Query::big([a, b].into_iter(), java()).unwrap();

    // `foo()` has no receiver, `this.baz()` has one; only the abstract and
    // interface methods lack a body.
    let source = r#"
        class A {
            abstract void foo();
            void bar() { foo(); this.baz(); }
        }
        interface I {
            void qux();
        }
    "#;
    assert_eq!(
        match_captures(&q, source),
        vec![
            (0, 0, "abstract void foo();".into()),
            (0, 0, "void qux();".into()),
            (1, 1, "foo()".into()),
        ]
    );

    // merging sources must behave like compiling the concatenated query
    let reference = Query::new(&format!("{a}\n{b}"), java()).unwrap();
    assert_eq!(
        match_captures(&q, source),
        match_captures(&reference, source)
    );
}

#[test]
fn big_matches_negated_fields_from_multi_list_chunks() {
    // A single chunk can hold several distinct negated lists, and the merge
    // must shift every one of them, not just the first.
    let c0 = "(method_declaration !body) @no_body\n(method_invocation !object) @no_object";
    let c1 = "(method_invocation !type_arguments) @no_type_args";
    let q = Query::big([c0, c1].into_iter(), java()).unwrap();

    // `foo()` is a receiver-less, type-argument-less call; `this.baz()` has a
    // receiver; `this.<String>generic()` has both a receiver and type
    // arguments. Only the abstract and interface methods lack a body.
    let source = r#"
        class A {
            abstract void foo();
            void bar() {
                foo();
                this.baz();
                this.<String>generic();
            }
        }
        interface I {
            void qux();
        }
    "#;
    assert_eq!(
        match_captures(&q, source),
        vec![
            (0, 0, "abstract void foo();".into()),
            (0, 0, "void qux();".into()),
            (1, 1, "foo()".into()),
            (2, 2, "foo()".into()),
            (2, 2, "this.baz()".into()),
        ]
    );

    // merging sources must behave like compiling the concatenated query
    let reference = Query::new(&format!("{c0}\n{c1}"), java()).unwrap();
    assert_eq!(
        match_captures(&q, source),
        match_captures(&reference, source)
    );
}

#[test]
fn big_deduplicates_negated_fields_across_chunks() {
    // Chunk b repeats chunk a's `!body` list, so the merge must reuse the
    // already-registered list instead of appending a duplicate, mirroring how
    // `ts_query__add_negated_fields` dedups within a single compilation.
    // Deduplication is internal, so this asserts behavioral parity: `Query::big`
    // must match a `Query::new` over the concatenated sources, which always
    // compiles the shared list once.
    let a = "(method_declaration !body) @no_body_a";
    let b = "(method_invocation !object) @no_object\n(method_declaration !body) @no_body_b";
    let q = Query::big([a, b].into_iter(), java()).unwrap();

    // `foo()` has no receiver, `this.baz()` has one; only the abstract and
    // interface methods lack a body.
    let source = r#"
        class A {
            abstract void foo();
            void bar() { foo(); this.baz(); }
        }
        interface I {
            void qux();
        }
    "#;
    // pattern 0 and 2 are the same `(method_declaration !body)` pattern from
    // the two chunks (captures `no_body_a`/`no_body_b`); pattern 1 is the
    // receiver-less method invocation `foo()`.
    assert_eq!(
        match_captures(&q, source),
        vec![
            (0, 0, "abstract void foo();".into()),
            (0, 0, "void qux();".into()),
            (1, 1, "foo()".into()),
            (2, 2, "abstract void foo();".into()),
            (2, 2, "void qux();".into()),
        ]
    );

    // merging sources must behave like compiling the concatenated query
    let reference = Query::new(&format!("{a}\n{b}"), java()).unwrap();
    assert_eq!(
        match_captures(&q, source),
        match_captures(&reference, source)
    );
}

/// Times compiling a query of `n` identical same-root patterns with
/// `Query::new`, taking the minimum of `samples` runs after one warmup run.
fn time_query_new(n: usize, samples: usize, lang: tsq_runner::Language) -> std::time::Duration {
    let source = shared_identifier_chunks(n, 1).concat();
    let _ = Query::new(&source, lang.clone()).unwrap(); // warmup
    let mut best = std::time::Duration::MAX;
    for _ in 0..samples {
        let start = std::time::Instant::now();
        let _ = Query::new(&source, lang.clone()).unwrap();
        best = best.min(start.elapsed());
    }
    best
}

/// `Query::new` grows superlinearly with the number of patterns: tree-sitter's
/// pattern-map insertion scans all previously inserted patterns with the same
/// root symbol (plus a memmove of the array) for every new pattern, an O(N²)
/// compile. Doubling the pattern count should therefore roughly quadruple the
/// compile time; we assert it clearly beats the linear bound (2x), with a
/// margin for timing noise.
#[test]
fn query_new_scales_superlinearly_with_pattern_count() {
    const N: usize = 500;
    const SAMPLES: usize = 3;
    let t_n = time_query_new(N, SAMPLES, java());
    let t_2n = time_query_new(2 * N, SAMPLES, java());
    eprintln!("Query::new compile: t({N})={t_n:?}, t({})={t_2n:?}", 2 * N);
    // Quadratic ⇒ t(2N) ≈ 4·t(N); linear ⇒ 2·t(N). 2.5 separates the two
    // with a comfortable margin for timing noise.
    assert!(
        t_2n > t_n.mul_f32(2.5),
        "query compilation should scale superlinearly with pattern count: \
         t({N})={t_n:?}, t({})={t_2n:?}",
        2 * N
    );
}

#[test]
fn big_matches_large_generated_query() {
    // A single `Query::new` compiles the whole query text at once, which is
    // O(N²) in the number of patterns (several seconds at N=3000 and growing
    // quadratically). `Query::big` compiles each source separately and merges
    // them, so it stays practical at sizes where `Query::new` becomes unusable.
    const N: usize = 3000;
    const CHUNK: usize = 300;
    let chunks = shared_identifier_chunks(N, CHUNK);
    let q = Query::big(chunks.iter().map(String::as_str), java()).unwrap();
    assert_eq!(q.pattern_count(), N);
    assert_eq!(q.enabled_pattern_count(), N);
    assert_eq!(q.capture_count(), 1);
    assert!(q.capture_index_for_name("cap").is_some());

    let source = "class A { int x = 1; int y = 2; String s; }";
    // identifiers: A, x, y, s; every one of the N patterns matches each of them
    let ids = ["A", "x", "y", "s"];
    let mut expected = vec![];
    for p in 0..N {
        expected.extend(ids.iter().map(|id| (p, 0, (*id).to_string())));
    }
    expected.sort();
    assert_eq!(match_captures(&q, source), expected);
}

#[test]
fn big_matches_immediate_predicates_end_to_end() {
    // `#EQ?`-style immediate predicates constrain the node they are attached
    // to at match time. Two chunks share the same `(#EQ? "foo")` predicate, so
    // the merge must attach each chunk's predicate to its (shifted) steps and
    // deduplicate the shared predicate onto one entry.
    let a = "(identifier) @a (#EQ? \"foo\")";
    let b = "(identifier) @b (#EQ? \"foo\")\n(string_literal) @s (#EQ? \"\\\"hi\\\"\")";
    let q = Query::big([a, b].into_iter(), java()).unwrap();

    let source = r#"class T { int foo; int bar; String s = "hi"; }"#;
    // Only `foo` satisfies `(#EQ? "foo")` among the identifiers (T, foo, bar,
    // s), and only the `"hi"` literal satisfies the string predicate; a query
    // without the predicates attached would match all of them. Pattern ids are
    // raw `PatternId`s, so the predicate-only patterns (one per `#EQ?`)
    // interleave at 1 and 3 between the real patterns 0, 2 and 4.
    assert_eq!(
        match_captures(&q, source),
        vec![
            (0, 0, "foo".into()),
            (2, 1, "foo".into()),
            (4, 2, "\"hi\"".into())
        ]
    );

    // merging sources must behave like compiling the concatenated query
    let reference = Query::new(&format!("{a}\n{b}"), java()).unwrap();
    assert_eq!(
        match_captures(&q, source),
        match_captures(&reference, source)
    );
}

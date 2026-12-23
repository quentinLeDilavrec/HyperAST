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

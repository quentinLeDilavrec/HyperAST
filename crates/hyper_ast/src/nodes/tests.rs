use super::*;
use crate::test_utils::simple_tree::{Ty, tree, tree_to_stores};
use crate::types::{Tree as _, Typed, WithChildren};

// kind 32 is "spaces" in the simple_tree test utils
const SPACES: u8 = 32;

/// ```text
/// 1
/// ├─ 2 "a"
/// ├─ 32 " "
/// └─ 3
///    ├─ 4 "b"
///    ├─ 32 "\n  "
///    └─ 5 "c"
/// ```
fn fixture() -> (
    crate::store::SimpleStores<
        crate::test_utils::simple_tree::TStore,
        crate::test_utils::simple_tree::NS<crate::test_utils::simple_tree::Tree>,
        crate::test_utils::simple_tree::LS<u16>,
    >,
    u16,
) {
    tree_to_stores(tree!(1; [
        tree!(2, "a"),
        tree!(SPACES, " "),
        tree!(3; [
            tree!(4, "b"),
            tree!(SPACES, "\n  "),
            tree!(5, "c"),
        ]),
    ]))
}

// region: Space

#[test]
fn space_display_and_debug_use_short_codes() {
    let all = [
        Space::Space,
        Space::NewLine,
        Space::CariageReturn,
        Space::Tabulation,
        Space::ParentIndentation,
    ];
    let display: String = all.iter().map(|s| format!("{}", s)).collect();
    let debug: String = all.iter().map(|s| format!("{:?}", s)).collect();
    assert_eq!(display, "snrt0");
    assert_eq!(debug, "snrt0");
}

#[test]
fn space_to_string_gives_actual_whitespace() {
    assert_eq!(Space::Space.to_string(), " ");
    assert_eq!(Space::NewLine.to_string(), "\n");
    assert_eq!(Space::CariageReturn.to_string(), "\r");
    assert_eq!(Space::Tabulation.to_string(), "\t");
}

#[test]
fn space_fmt_expands_parent_indentation() {
    let mut out = String::new();
    for s in [
        Space::Space,
        Space::NewLine,
        Space::CariageReturn,
        Space::Tabulation,
        Space::ParentIndentation,
    ] {
        s.fmt(&mut out, "<indent>").unwrap();
    }
    assert_eq!(out, " \n\r\t<indent>");
}

#[test]
fn format_indentation_maps_whitespace() {
    use Space::{CariageReturn, NewLine, ParentIndentation, Space as Sp, Tabulation};
    assert_eq!(
        Space::format_indentation(b" \n\t\r\x0c"),
        vec![Sp, NewLine, Tabulation, CariageReturn, Sp]
    );
    assert_eq!(Space::format_indentation(b""), vec![]);
}

#[test]
fn format_indentation_is_lenient_with_non_whitespace() {
    assert_eq!(Space::format_indentation(b"a"), vec![Space::Space]);
}

#[test]
fn try_format_indentation_is_strict() {
    use Space::{CariageReturn, NewLine, ParentIndentation, Space as Sp, Tabulation};
    assert_eq!(
        Space::try_format_indentation(b" \n\t\r\x0c"),
        Some(vec![Sp, NewLine, Tabulation, CariageReturn, Sp])
    );
    assert_eq!(Space::try_format_indentation(b""), Some(vec![]));
    assert_eq!(Space::try_format_indentation(b" a "), None);
}

#[test]
fn replace_indentation_exact_match() {
    use Space::{CariageReturn, NewLine, ParentIndentation, Space as Sp, Tabulation};
    let ind = [NewLine, Sp, Sp];
    assert_eq!(
        Space::replace_indentation(&ind, &[NewLine, Sp, Sp]),
        vec![ParentIndentation]
    );
}

#[test]
fn replace_indentation_keeps_remainder() {
    use Space::{CariageReturn, NewLine, ParentIndentation, Space as Sp, Tabulation};
    let ind = [NewLine, Sp, Sp];
    assert_eq!(
        Space::replace_indentation(&ind, &[NewLine, Sp, Sp, Sp]),
        vec![ParentIndentation, Sp]
    );
}

#[test]
fn replace_indentation_repeated() {
    use Space::{CariageReturn, NewLine, ParentIndentation, Space as Sp, Tabulation};
    let ind = [NewLine, Sp];
    assert_eq!(
        Space::replace_indentation(&ind, &[NewLine, Sp, NewLine, Sp]),
        vec![ParentIndentation, ParentIndentation]
    );
}

#[test]
fn replace_indentation_restarts_after_partial_match() {
    use Space::{CariageReturn, NewLine, ParentIndentation, Space as Sp, Tabulation};
    let ind = [NewLine, Sp];
    assert_eq!(
        Space::replace_indentation(&ind, &[NewLine, NewLine, Sp]),
        vec![NewLine, ParentIndentation]
    );
    assert_eq!(
        Space::replace_indentation(&ind, &[NewLine, NewLine, NewLine, Sp, Tabulation]),
        vec![NewLine, NewLine, ParentIndentation, Tabulation]
    );
}

#[test]
fn replace_indentation_without_match_is_identity() {
    use Space::{CariageReturn, NewLine, ParentIndentation, Space as Sp, Tabulation};
    let spaces = [NewLine, Tabulation, Sp];
    assert_eq!(
        Space::replace_indentation(&[NewLine, Sp], &spaces),
        spaces
    );
    assert_eq!(Space::replace_indentation(&[], &spaces), spaces);
    assert_eq!(Space::replace_indentation(&[NewLine], &[]), vec![]);
}

// endregion

// region: escape

#[test]
fn escape_special_chars() {
    assert_eq!(escape("a b"), "a b");
    assert_eq!(escape("\x08\x0c\n\r\t"), "\\b\\f\\n\\r\\t");
    assert_eq!(escape("\"\\"), "\\\"\\\\");
    assert_eq!(escape("\x01\x7f"), "\\u0001\\u007F");
}

#[test]
fn escape_non_ascii_as_utf16() {
    assert_eq!(escape("é"), "\\u00E9");
    // outside of the BMP: surrogate pair
    assert_eq!(escape("😀"), "\\uD83D\\uDE00");
}

// endregion

// region: CompressedNode

type CNode = CompressedNode<u16, u16, Ty>;

#[test]
fn compressed_node_new_picks_the_smallest_variant() {
    assert_eq!(CNode::new(Ty(1), None, vec![]), CNode::Type(Ty(1)));
    assert_eq!(
        CNode::new(Ty(1), Some(7), vec![]),
        CNode::Label {
            kind: Ty(1),
            label: 7
        }
    );
    assert_eq!(
        CNode::new(Ty(1), None, vec![3, 4]),
        CNode::Children2 {
            kind: Ty(1),
            children: [3, 4]
        }
    );
    assert_eq!(
        CNode::new(Ty(1), None, vec![3]),
        CNode::Children {
            kind: Ty(1),
            children: vec![3].into()
        }
    );
    assert_eq!(
        CNode::new(Ty(1), None, vec![3, 4, 5]),
        CNode::Children {
            kind: Ty(1),
            children: vec![3, 4, 5].into()
        }
    );
}

#[test]
fn compressed_node_eq_distinguishes_variants() {
    assert_ne!(CNode::Type(Ty(1)), CNode::Type(Ty(2)));
    assert_ne!(
        CNode::Type(Ty(1)),
        CNode::Label {
            kind: Ty(1),
            label: 0
        }
    );
    assert_eq!(CNode::Spaces(3), CNode::Spaces(3));
    assert_ne!(CNode::Spaces(3), CNode::Spaces(4));
}

#[test]
fn compressed_node_children_access() {
    let two = CNode::new(Ty(1), None, vec![3, 4]);
    let three = CNode::new(Ty(1), None, vec![3, 4, 5]);
    let leaf = CNode::new(Ty(1), None, vec![]);

    assert_eq!(two.child_count(), 2);
    assert_eq!(three.child_count(), 3);
    assert_eq!(leaf.child_count(), 0);

    assert_eq!(two.child(&0), Some(3));
    assert_eq!(two.child(&1), Some(4));
    assert_eq!(two.child(&2), None);
    assert_eq!(three.child(&2), Some(5));
    assert_eq!(three.child(&3), None);
    assert_eq!(leaf.child(&0), None);

    assert_eq!(two.child_rev(&0), Some(4));
    assert_eq!(two.child_rev(&1), Some(3));
    assert_eq!(two.child_rev(&2), None);
    assert_eq!(three.child_rev(&0), Some(5));
    assert_eq!(three.child_rev(&2), Some(3));
    assert_eq!(three.child_rev(&3), None);
    assert_eq!(leaf.child_rev(&0), None);

    let cs: Vec<u16> = three.children().unwrap().into();
    assert_eq!(cs, vec![3, 4, 5]);
    let cs: Vec<u16> = two.children().unwrap().into();
    assert_eq!(cs, vec![3, 4]);
    let cs: Vec<u16> = leaf.children().unwrap().into();
    assert_eq!(cs, Vec::<u16>::new());
}

#[test]
fn compressed_node_traits() {
    use crate::types::Labeled;
    let leaf = CNode::new(Ty(1), None, vec![]);
    let labeled = CNode::new(Ty(2), Some(7), vec![]);
    let inner = CNode::new(Ty(3), None, vec![3, 4]);

    assert_eq!(leaf.get_type(), Ty(1));
    assert_eq!(labeled.get_type(), Ty(2));
    assert_eq!(inner.get_type(), Ty(3));

    assert!(!leaf.has_children() && !leaf.has_label());
    assert!(!labeled.has_children() && labeled.has_label());
    assert!(inner.has_children() && !inner.has_label());

    assert_eq!(leaf.try_get_label(), None);
    assert_eq!(labeled.try_get_label(), Some(&7));
    assert_eq!(inner.try_get_label(), None);
    assert_eq!(labeled.get_label_unchecked(), &7);
}

// endregion

// region: TextSerializer

#[test]
fn text_serializer_roundtrips_text() {
    let (stores, root) = fixture();
    let s = TextSerializer::new(&stores, root).to_string();
    assert_eq!(s, "a b\n  c");
}

#[test]
fn text_serializer_on_a_single_node() {
    let (stores, root) = tree_to_stores(tree!(2, "abc"));
    assert_eq!(TextSerializer::new(&stores, root).to_string(), "abc");
}

#[test]
fn text_serializer_writes_kind_of_unlabeled_leaves() {
    let (stores, root) = tree_to_stores(tree!(1; [tree!(7), tree!(SPACES, " "), tree!(8)]));
    assert_eq!(TextSerializer::new(&stores, root).to_string(), "7 8");
}

#[test]
fn text_serializer_with_unlabeled_spaces() {
    let (stores, root) = tree_to_stores(tree!(1; [tree!(2, "a"), tree!(SPACES), tree!(3, "b")]));
    assert_eq!(TextSerializer::new(&stores, root).to_string(), "ab");
}

#[test]
fn text_serializer2_matches_text_serializer() {
    let (stores, root) = fixture();
    assert_eq!(
        TextSerializer2::new(&stores, root).to_string(),
        TextSerializer::new(&stores, root).to_string()
    );
}

// endregion

// region: JsonSerializer

#[test]
fn json_serializer_without_spaces() {
    let (stores, root) = fixture();
    let s = JsonSerializer::<_, _, false>::new(&stores, root).to_string();
    assert_eq!(
        s,
        concat!(
            r#"{"kind":"1","children":["#,
            r#"{"kind":"2","label":"a"},"#,
            r#"{"kind":"3","children":["#,
            r#"{"kind":"4","label":"b"},"#,
            r#"{"kind":"5","label":"c"}"#,
            r#"]}"#,
            r#"]}"#,
        )
    );
}

#[test]
fn json_serializer_with_spaces() {
    let (stores, root) = fixture();
    let s = JsonSerializer::<_, _, true>::new(&stores, root).to_string();
    assert_eq!(
        s,
        concat!(
            r#"{"kind":"1","children":["#,
            r#"{"kind":"2","label":"a"},"#,
            r#"{"kind":"spaces","label":" "},"#,
            r#"{"kind":"3","children":["#,
            r#"{"kind":"4","label":"b"},"#,
            r#"{"kind":"spaces","label":"\n  "},"#,
            r#"{"kind":"5","label":"c"}"#,
            r#"]}"#,
            r#"]}"#,
        )
    );
}

#[test]
fn json_serializer_has_no_dangling_commas_around_skipped_spaces() {
    let (stores, root) = tree_to_stores(tree!(1; [
        tree!(SPACES, " "),
        tree!(2, "a"),
        tree!(SPACES, " "),
        tree!(SPACES, " "),
        tree!(3, "b"),
        tree!(SPACES, " "),
    ]));
    let s = JsonSerializer::<_, _, false>::new(&stores, root).to_string();
    assert_eq!(
        s,
        r#"{"kind":"1","children":[{"kind":"2","label":"a"},{"kind":"3","label":"b"}]}"#
    );
}

#[test]
fn json_serializer_only_spaces_children() {
    let (stores, root) = tree_to_stores(tree!(1; [tree!(SPACES, " ")]));
    let s = JsonSerializer::<_, _, false>::new(&stores, root).to_string();
    assert_eq!(s, r#"{"kind":"1","children":[]}"#);
}

#[test]
fn json_serializer_leaf_without_label() {
    let (stores, root) = tree_to_stores(tree!(1; [tree!(6)]));
    let s = JsonSerializer::<_, _, false>::new(&stores, root).to_string();
    assert_eq!(s, r#"{"kind":"1","children":["6"]}"#);
}

#[test]
fn json_serializer_escapes_labels() {
    let (stores, root) = tree_to_stores(tree!(2, "a\"b\\c\n"));
    let s = JsonSerializer::<_, _, false>::new(&stores, root).to_string();
    assert_eq!(s, r#"{"kind":"2","label":"a\"b\\c\n"}"#);
}

#[test]
fn json_serializer_node_with_label_and_children() {
    let (stores, root) = tree_to_stores(tree!(1, "l"; [tree!(2, "a")]));
    let s = JsonSerializer::<_, _, false>::new(&stores, root).to_string();
    assert_eq!(
        s,
        r#"{"kind":"1","label":"l","children":[{"kind":"2","label":"a"}]}"#
    );
}

#[test]
fn json_serializer_spaces_without_label() {
    let (stores, root) = tree_to_stores(tree!(1; [tree!(SPACES), tree!(2, "a")]));
    let s = JsonSerializer::<_, _, true>::new(&stores, root).to_string();
    assert_eq!(
        s,
        r#"{"kind":"1","children":[{"kind":"spaces","label":""},{"kind":"2","label":"a"}]}"#
    );
}

#[test]
fn json_serializer2_matches_json_serializer() {
    let (stores, root) = fixture();
    assert_eq!(
        JsonSerializer2::<_, _, true>::new(&stores, root).to_string(),
        JsonSerializer::<_, _, true>::new(&stores, root).to_string()
    );
    assert_eq!(
        JsonSerializer2::<_, _, false>::new(&stores, root).to_string(),
        JsonSerializer::<_, _, false>::new(&stores, root).to_string()
    );
}

// endregion

// region: SexpSerializer / PrettyPrinter

#[test]
fn sexp_serializer() {
    let (stores, root) = fixture();
    let s = SexpSerializer::new(&stores, root).to_string();
    assert_eq!(
        s,
        r#"(1
  (2="a")
  (3
    (4="b")
    (5="c")
  )
)"#
    );
}

#[test]
fn sexp_serializer_leaf_without_label() {
    let (stores, root) = tree_to_stores(tree!(1; [tree!(6)]));
    let s = SexpSerializer::new(&stores, root).to_string();
    assert_eq!(s, "(1\n  \"6\"\n)");
}

#[test]
fn sexp_serializer_escapes() {
    let (stores, root) = tree_to_stores(tree!(2, "a\"\n"));
    let s = SexpSerializer::new(&stores, root).to_string();
    assert_eq!(s, r#"(2="a\"\n")"#);
}

#[test]
fn pretty_printer_text_concatenates_leaves_without_spaces() {
    let (stores, root) = fixture();
    let s = PrettyPrinter::<_, _, Text, false>::new(&stores, root).to_string();
    assert_eq!(s, "abc");
}

// endregion

// region: SimpleSerializer

/// whitespace-normalize each line to ease comparison (the format pads lines)
fn lines(s: &str) -> Vec<String> {
    s.lines()
        .map(|l| l.split_whitespace().collect::<Vec<_>>().join(" "))
        .collect()
}

#[test]
fn structure_serializer() {
    let (stores, root) = fixture();
    let s = StructureSerializer::new(&stores, root).to_string();
    assert_eq!(lines(&s), ["(1)", "(2) 0", "(3) 2", "(4) 2.0", "(5) 2.2"]);
}

#[test]
fn structure_serializer_indents_and_pads() {
    let (stores, root) = fixture();
    let s = StructureSerializer::new(&stores, root).to_string();
    let l: Vec<_> = s.lines().collect();
    assert!(l[0].starts_with("(1) "));
    assert!(l[1].starts_with("  (2) "));
    assert!(l[3].starts_with("    (4) "));
    // path column is aligned
    assert_eq!(l[1].find('0'), Some(50));
    assert_eq!(l[2].find('2'), Some(50));
}

#[test]
fn label_serializer_shows_labels() {
    let (stores, root) = fixture();
    let s = LabelSerializer::new(&stores, root).to_string();
    assert_eq!(
        lines(&s),
        ["(1)", "(2='a') 0", "(3) 2", "(4='b') 2.0", "(5='c') 2.2"]
    );
}

#[test]
fn simple_serializer_truncates_long_labels_on_char_boundaries() {
    let label = format!("a{}", "é".repeat(20));
    let (stores, root) = tree_to_stores(tree!(1; [tree!(2, label.as_str())]));
    let s = LabelSerializer::new(&stores, root).to_string();
    assert_eq!(
        lines(&s),
        ["(1)".to_string(), format!("(2='a{}...') 0", "é".repeat(19))]
    );
}

#[test]
fn simple_serializer_does_not_truncate_labels_of_20_chars() {
    let label = "x".repeat(20);
    let (stores, root) = tree_to_stores(tree!(1; [tree!(2, label.as_str())]));
    let s = LabelSerializer::new(&stores, root).to_string();
    assert_eq!(lines(&s), ["(1)".to_string(), format!("(2='{label}') 0")]);
}

// endregion

//! `resolve_range` is used to find the node to track from a byte range,
//! when the range is exactly the one of a node (e.g., the match of a previous tracking step),
//! it should give back that very node. Otherwise, the tracking looses precision at each step.

use hyperast::position::{compute_range, resolve_range};
use hyperast::store::SimpleStores;
use hyperast_gen_ts_cpp::TStore;

const TEXT: &str = "constexpr int A = 1;\nconstexpr int B = 2;\nconstexpr int C = 3;\n";

/// Parse `text`, resolve `range` to a node and gives back the range of that node.
fn resolve_in(text: &str, range: (usize, usize)) -> (usize, usize) {
    let text = text;
    let mut stores = SimpleStores::<TStore>::default();
    let mut md_cache = Default::default();
    let mut tree_gen = hyperast_gen_ts_cpp::legion::CppTreeGen::new(&mut stores, &mut md_cache);
    let tree = hyperast_gen_ts_cpp::legion::tree_sitter_parse(text.as_bytes());
    let root = tree_gen
        .generate_file(b"", text.as_bytes(), tree.walk())
        .local
        .compressed_node;
    let (_, offsets) = resolve_range(root, range.0, Some(range.1), &stores);
    let (start, end, _) = compute_range(root, &mut offsets.into_iter(), &stores);
    (start, end)
}

fn resolve(range: (usize, usize)) -> (usize, usize) {
    resolve_in(TEXT, range)
}

/// Preprocessor directives end with a newline that must not shift the following ranges.
#[test]
fn resolve_exact_node_range_after_directives() {
    let text =
        "#ifndef H\n#define H\n#include <a>\nconstexpr int A = 1;\nconstexpr int B = 2;\n#endif\n";
    for s in ["constexpr int A = 1;", "constexpr int B = 2;", "B = 2"] {
        let start = text.find(s).unwrap();
        let range = (start, start + s.len());
        assert_eq!(resolve_in(text, range), range, "lost precision on `{s}`");
    }
}

fn range_of(s: &str) -> (usize, usize) {
    let start = TEXT.find(s).unwrap();
    (start, start + s.len())
}

#[test]
fn resolve_exact_node_range() {
    for s in [
        "constexpr int A = 1;",
        "constexpr int B = 2;",
        "constexpr int C = 3;",
    ] {
        let range = range_of(s);
        assert_eq!(resolve(range), range, "lost precision on `{s}`");
    }
}

/// Ranges of nodes at different depths.
#[test]
fn resolve_exact_inner_node_range() {
    for s in ["B", "2", "B = 2", "constexpr", "int"] {
        let range = range_of(s);
        assert_eq!(resolve(range), range, "lost precision on `{s}`");
    }
}

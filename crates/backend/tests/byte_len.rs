//! The byte lengths stored in the HyperAST must match the source text,
//! otherwise ranges computed on the text do not match ranges in the HyperAST.

use hyperast::store::SimpleStores;
use hyperast::store::defaults::NodeIdentifier;
use hyperast::types::{Children, HyperAST, WithChildren, WithSerialization};
use hyperast_gen_ts_cpp::TStore;

/// The tree generators that can be used to process C++ files.
#[derive(Clone, Copy, Debug)]
enum Gen {
    /// used with precomputed queries
    Legion,
    /// used by default when processing repositories
    LegionTsSimp,
}

const GENS: [Gen; 2] = [Gen::Legion, Gen::LegionTsSimp];

fn build(gen_: Gen, text: &str) -> (SimpleStores<TStore>, NodeIdentifier) {
    let mut stores = SimpleStores::<TStore>::default();
    let tree = hyperast_gen_ts_cpp::legion::tree_sitter_parse(text.as_bytes());
    let root = match gen_ {
        Gen::Legion => {
            let mut md_cache = Default::default();
            let mut tree_gen =
                hyperast_gen_ts_cpp::legion::CppTreeGen::new(&mut stores, &mut md_cache);
            let f = tree_gen.generate_file(b"", text.as_bytes(), tree.walk());
            f.local.compressed_node
        }
        Gen::LegionTsSimp => {
            let mut tree_gen = hyperast_gen_ts_cpp::legion_ts_simp::CppTreeGen::bare(&mut stores);
            let f = tree_gen.generate_file(b"", text.as_bytes(), tree.walk());
            f.local.compressed_node
        }
    };
    (stores, root)
}

/// Check that the serialization gives back the text.
fn check(text: &str) {
    for g in GENS {
        let (stores, root) = build(g, text);
        let ser = hyperast::nodes::TextSerializer::new(&stores, root).to_string();
        let len = stores.resolve(&root).try_bytes_len();
        assert_eq!(ser, text, "{g:?}");
        assert_eq!(len, Some(text.len()), "{g:?}");
    }
}

/// Check that the children byte lengths add up to the node length, everywhere.
fn check_sums(text: &str) {
    for g in GENS {
        check_sums_with(g, text);
    }
}

fn check_sums_with(g: Gen, text: &str) {
    let (stores, root) = build(g, text);
    let ser = hyperast::nodes::TextSerializer::new(&stores, root).to_string();
    if let Some(i) = ser.bytes().zip(text.bytes()).position(|(a, b)| a != b) {
        let around = |s: &str| s[i.saturating_sub(40)..(i + 40).min(s.len())].to_string();
        eprintln!(
            "{g:?}: serialization differs at {i}:\n{:?}\n{:?}",
            around(&ser),
            around(text)
        );
    }
    // first node (in pre-order) whose children do not add up
    let mut stack = vec![(root, 0usize, vec![])];
    while let Some((id, offset, path)) = stack.pop() {
        let n = stores.resolve(&id);
        let Some(cs) = n.children() else { continue };
        let len = n.try_bytes_len().unwrap();
        let mut sum = 0;
        let mut children = vec![];
        for (i, c) in cs.enumerate() {
            let l = stores.resolve(&c).try_bytes_len().unwrap();
            let mut p: Vec<usize> = path.clone();
            p.push(i);
            children.push((c, offset + sum, p));
            sum += l;
        }
        if sum != len {
            for (c, o, _) in &children {
                let n = stores.resolve(c);
                eprintln!(
                    "  child {o}: len={:?} {:?}",
                    n.try_bytes_len(),
                    &text[*o..(*o + n.try_bytes_len().unwrap()).min(text.len())]
                );
            }
        }
        assert_eq!(
            sum,
            len,
            "{g:?}: children do not add up at {path:?} {offset}..{}: {:?}",
            offset + len,
            &text[offset..(offset + len).min(text.len())]
        );
        stack.extend(children.into_iter().rev());
    }
}

#[ignore] // needs a local clone of Stockfish
#[test]
fn stockfish_types_h() {
    let out = std::process::Command::new("git")
        .args([
            "show",
            "f3bfce353168b03e4fedce515de1898c691f81ec:src/types.h",
        ])
        .current_dir("/tmp/hyperastgitresources/repo/official-stockfish/Stockfish")
        .output()
        .unwrap();
    check_sums(&String::from_utf8(out.stdout).unwrap());
}

#[ignore] // needs a local clone of Stockfish
#[test]
fn stockfish_old_types_h() {
    for rev in ["b84af67f4c", "b84af67f4c^", "e8b7109eff"] {
        let out = std::process::Command::new("git")
            .args(["show", &format!("{rev}:src/types.h")])
            .current_dir("/tmp/hyperastgitresources/repo/official-stockfish/Stockfish")
            .output()
            .unwrap();
        eprintln!("{rev}");
        check_sums(&String::from_utf8(out.stdout).unwrap());
    }
}

#[test]
fn if_else_with_blank_lines() {
    check("#if A\n\nint f() { return 1; }\n\n#else\n\nint f() {\n  return 2;\n}\n\n#endif\n");
    check_sums("#if A\n\nint f() { return 1; }\n\n#else\n\nint f() {\n  return 2;\n}\n\n#endif\n");
}

#[test]
fn newline_token_with_blank_line() {
    check("#if A\n\nint f();\n#endif\n");
    check("#if A\nint f();\n#endif\n\n#if B\n\nint g();\n#endif\n");
}

#[test]
fn endif_with_trailing_comment() {
    check("#ifndef A\n#define A\nint a;\n\n#endif // #ifndef A\n");
    check_sums("#ifndef A\n#define A\nint a;\n\n#endif // #ifndef A\n");
}

#[test]
fn if_else_simple() {
    check_sums("#if A\nint f();\n#else\nint g();\n#endif\n");
}

/// Unlabeled leaves are deduplicated by kind, but their text may differ (`#include` vs `#  include`).
#[test]
fn unlabeled_leaf_with_different_text() {
    check_sums("#include <a>\n#if A\n#  include <b>\n#endif\n");
}

#[test]
fn spaced_directive_keyword() {
    check_sums("#if A\n#  include <a> // c\n#endif\n");
    check_sums(
        "#if defined(_WIN64)\n#  include <intrin.h> // MSVC\n#  define IS_64BIT\n#  define USE_BSFQ\n#endif\n",
    );
}

#[test]
fn line_continuation_in_directive() {
    check_sums("#if defined(A) \\\n      && defined(B)\nint a;\n#endif\n");
}

#[test]
fn include() {
    check("#include <a>\nint a;\n");
    check_sums("#include <a>\nint a;\n");
}
#[test]
fn define() {
    check("#define A 1\nint a;\n");
    check_sums("#define A 1\nint a;\n");
}
#[test]
fn ifndef() {
    check("#ifndef A\nint a;\n#endif\n");
    check_sums("#ifndef A\nint a;\n#endif\n");
}
#[test]
fn plain() {
    check("int a;\nint b;\n");
    check_sums("int a;\nint b;\n");
}

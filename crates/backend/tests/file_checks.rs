//! The file level checks of the tree generators log an error when bytes are lost or duplicated,
//! these tests check that behavior: the error is logged when the check fails, and never otherwise.

use std::sync::Mutex;

use hyperast::store::SimpleStores;
use hyperast::store::defaults::NodeIdentifier;
use hyperast::tree_gen::bytes_checks::{bytes_len, children_add_up};
use hyperast::types::WithChildren;
use hyperast_gen_ts_cpp::TStore;

static ERRORS: Mutex<Vec<String>> = Mutex::new(Vec::new());

struct Capture;

impl log::Log for Capture {
    fn enabled(&self, m: &log::Metadata) -> bool {
        m.level() <= log::Level::Error
    }
    fn log(&self, r: &log::Record) {
        if self.enabled(r.metadata()) {
            ERRORS.lock().unwrap().push(r.args().to_string());
        }
    }
    fn flush(&self) {}
}

/// Tests share the process, thus the logger is set once and tests are serialized
/// (they share the captured errors).
fn install_logger() -> std::sync::MutexGuard<'static, ()> {
    static LOCK: Mutex<()> = Mutex::new(());
    static ONCE: std::sync::Once = std::sync::Once::new();
    let guard = LOCK.lock().unwrap_or_else(|e| e.into_inner());
    ONCE.call_once(|| {
        log::set_logger(&Capture).unwrap();
        log::set_max_level(log::LevelFilter::Error);
    });
    take_errors();
    guard
}

fn take_errors() -> Vec<String> {
    std::mem::take(&mut *ERRORS.lock().unwrap())
}

fn build_legion(name: &[u8], text: &str) -> (SimpleStores<TStore>, NodeIdentifier) {
    let mut stores = SimpleStores::<TStore>::default();
    let mut md_cache = Default::default();
    let mut tree_gen = hyperast_gen_ts_cpp::legion::CppTreeGen::new(&mut stores, &mut md_cache);
    let tree = hyperast_gen_ts_cpp::legion::tree_sitter_parse(text.as_bytes());
    let f = tree_gen.generate_file(name, text.as_bytes(), tree.walk());
    let root = f.local.compressed_node;
    (stores, root)
}

fn build_simp(name: &[u8], text: &str) -> (SimpleStores<TStore>, NodeIdentifier) {
    let mut stores = SimpleStores::<TStore>::default();
    let mut tree_gen = hyperast_gen_ts_cpp::legion_ts_simp::CppTreeGen::bare(&mut stores);
    let tree = hyperast_gen_ts_cpp::legion::tree_sitter_parse(text.as_bytes());
    let f = tree_gen.generate_file(name, text.as_bytes(), tree.walk());
    let root = f.local.compressed_node;
    (stores, root)
}

/// Inputs that were problematic: directives with spaces or blank lines,
/// line continuations, and files with or without a trailing newline.
const TEXTS: [&str; 9] = [
    // trailing comment after the last directive, as in Stockfish's `benchmark.h`
    "#ifndef A\n#define A\nint a;\n\n#endif // #ifndef A\n",
    "#ifndef A\n#define A\nint a;\n#endif // A",
    "int a;\n",
    "int a;",
    "#include <a>\nint a;\n",
    "#if A\n#  include <a> // c\n#  define B\n#endif\n",
    "#if A\n\nint f() { return 1; }\n\n#else\n\nint g() {}\n\n#endif\n",
    "#if defined(A) \\\n      && defined(B)\nint a;\n#endif\n",
    "#include <a>\n#include <b>\n#  include <c>\n#include <d>",
];

/// The final whitespace of a file, when it is not part of the root node,
/// must advance the cursor, otherwise the generator reports lost bytes.
#[test]
fn final_space_after_last_node() {
    let _guard = install_logger();
    for text in [
        "#if A\n#endif\n",
        "#if A\n#endif // c\n",
        "#if A\n#endif // c",
        "#if A\n#endif /* c */\n",
        "int a; // c\n",
        "int a;\n// c\n",
        "#define A 1 // c\n",
        "#include <a> // c\n",
    ] {
        for build in [build_legion, build_simp] {
            build(b"f.cpp", text);
            let errors = take_errors();
            assert!(errors.is_empty(), "{text:?}: {errors:?}");
        }
    }
}

#[test]
fn file_level_checks() {
    let _guard = install_logger();

    // no error is logged when the bytes are all accounted for
    for text in TEXTS {
        for build in [build_legion, build_simp] {
            let (stores, root) = build(b"file.cpp", text);
            let errors = take_errors();
            assert!(
                errors.is_empty(),
                "unexpected errors for {text:?}: {errors:?}"
            );
            assert_eq!(bytes_len(&stores, &root), Some(text.len()), "{text:?}");
        }
    }

    // the check itself reports a discrepancy, and only when there is one
    let text = "#if A\n#  include <a> // c\n#  define B\n#endif\n";
    let (stores, root) = build_legion(b"file.cpp", text);
    let children: Vec<_> = {
        use hyperast::types::HyperAST;
        let n = stores.resolve(&root);
        n.children().unwrap().enumerate().map(|(_, c)| c).collect()
    };
    assert!(children_add_up(&stores, &children, text.len()));
    assert!(!children_add_up(&stores, &children, text.len() + 1));
    assert!(!children_add_up(&stores, &children, text.len() - 1));
    assert!(!children_add_up(&stores, &children[1..], text.len()));
}

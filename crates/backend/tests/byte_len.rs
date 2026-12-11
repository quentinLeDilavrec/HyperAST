//! The byte lengths stored in the HyperAST must match the source text,
//! otherwise ranges computed on the text do not match ranges in the HyperAST.

use hyperast::store::SimpleStores;
use hyperast::types::{HyperAST, WithSerialization};
use hyperast_gen_ts_cpp::TStore;

fn check(text: &str) {
    let mut stores = SimpleStores::<TStore>::default();
    let mut md_cache = Default::default();
    let mut tree_gen = hyperast_gen_ts_cpp::legion::CppTreeGen::new(&mut stores, &mut md_cache);
    let tree = hyperast_gen_ts_cpp::legion::tree_sitter_parse(text.as_bytes());
    let root = tree_gen
        .generate_file(b"", text.as_bytes(), tree.walk())
        .local
        .compressed_node;
    let ser = hyperast::nodes::TextSerializer::new(&stores, root).to_string();
    let len = stores.resolve(&root).try_bytes_len();
    eprintln!("{text:?}\n{ser:?}\nlen: {len:?} vs {}", text.len());
    assert_eq!(ser, text);
    assert_eq!(len, Some(text.len()));
}

#[test]
fn include() {
    check("#include <a>\nint a;\n");
}
#[test]
fn define() {
    check("#define A 1\nint a;\n");
}
#[test]
fn ifndef() {
    check("#ifndef A\nint a;\n#endif\n");
}
#[test]
fn plain() {
    check("int a;\nint b;\n");
}

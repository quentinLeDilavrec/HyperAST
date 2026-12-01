use hyperast::{
    nodes::{SyntaxSerializer, TextSerializer},
    store::SimpleStores,
    tree_gen::utils_ts,
    types::{HyperType, LabelStore},
};

use crate::{TStore, TType, tests::test_cases::CASE_1_10};

#[test]
fn test_stats() {
    let mut stores = SimpleStores::<TStore>::default();
    let mut md_cache = Default::default();
    let mut r#gen = crate::legion_with_refs::JavaTreeGen::new(&mut stores, &mut md_cache);
    let text = CASE_1_10;
    let tree = utils_ts::tree_sitter_parse(text.as_bytes(), &crate::language());
    eprintln!("{}", tree.root_node().to_sexp());
    let name = b"";
    let f = r#gen.generate_file(name, text.as_bytes(), tree.walk());
    let id = f.local.compressed_node;
    println!("{}", SyntaxSerializer::new(&stores, id));
    println!("\n{}", TextSerializer::new(&stores, id));
    assert_eq!(text, TextSerializer::new(&stores, id).to_string());
    dbg!(&f.local.metrics);

    let (labels, kinds) = stores.node_store.inner.print_shape_stats::<TType>();
    for (id, label) in labels {
        println!(
            "{:016b}: `{}`",
            id,
            stores.label_store.resolve(&label).escape_default()
        );
    }
    for (id, kind) in kinds {
        println!("{:016b}: `{}`", id, kind.as_static_str());
    }
}

use std::io::{Write, stdout};

use hyperast::tree_gen::utils_ts::tree_sitter_parse;

use super::test_cases::*;
use crate::append_only::JavaTreeGen;
use crate::append_only::NodeIdentifier;
use crate::append_only::SimpleStores;
use crate::types::TStore;

fn run(text: &[u8]) {
    let (stores, id) = prepare(text);

    println!();
    println!("{}", hyperast::nodes::SyntaxSerializer::new(&stores, id));
    println!("{}", hyperast::nodes::SexpSerializer::new(&stores, id));
    stdout().flush().unwrap();
    let res = hyperast::nodes::TextSerializer::new(&stores, id).to_string();
    println!("{}", res);

    assert_eq!(res, std::str::from_utf8(text).unwrap());
}

fn prepare(text: &[u8]) -> (SimpleStores<TStore>, NodeIdentifier) {
    let mut stores = SimpleStores::<TStore>::default();
    let mut md_cache = Default::default();
    let mut java_tree_gen = JavaTreeGen::new(&mut stores, &mut md_cache);

    let tree = tree_sitter_parse(text, &crate::language());
    println!("{}", tree.root_node().to_sexp());
    let full_node = java_tree_gen.generate_file(b"", text, tree.walk());
    (stores, full_node.local.compressed_node)
}

macro_rules! parametrized_test {
    ($m:ident, $in:ident => $t:block, $($case:ident),* $(,)?) => {
        #[allow(non_snake_case)]
        mod $m {$(
            mod $case {
                #[test]
                fn $m() {
                    use super::super::*;
                    match $case {
                        $in => { $t },
                    }
                }
            }
        )*}
    };
}

#[test]
fn aaa() {}

parametrized_test! { test_bij, text => {
        let (stores, id) = prepare(text.as_bytes());
        let res = hyperast::nodes::TextSerializer::new(&stores, id).to_string();
        // println!("{}", res);
        assert_eq!(res, text);
    },
    CASE_1,
    CASE_1_1,
    CASE_1_2,
    CASE_1_3,
    CASE_1_4,
    CASE_1_5,
    CASE_1_6,
    CASE_1_7,
    CASE_1_8,
    CASE_1_9,
    CASE_1_10,
    CASE_2,
    CASE_3,
    CASE_4,
    CASE_5,
    CASE_6,
    CASE_7,
    CASE_8,
    CASE_8_1,
    CASE_9,
    CASE_10,
    CASE_11,
    CASE_11_BIS,
    CASE_12,
    CASE_13,
    CASE_14,
    CASE_15,
    CASE_15_1,
    CASE_15_2,
    CASE_16,
    CASE_17,
    CASE_18,
    CASE_19,
    CASE_20,
    CASE_21,
    CASE_22,
    CASE_23,
    CASE_24,
    CASE_25,
    CASE_26,
    CASE_27,
    CASE_28,
    CASE_29,
    CASE_30,
    CASE_31,
    CASE_32,
    CASE_33,
}

/// The same source must produce the same tree in `legion` and `append_only`
fn compare_with_legion(text: &str) {
    use hyperast::types::{HyperAST, WithHashs, WithStats};
    let (stores, id) = prepare(text.as_bytes());

    let mut l_stores = hyperast::store::SimpleStores::<TStore>::default();
    let mut md_cache = Default::default();
    let mut gen_ = crate::legion_with_refs::JavaTreeGen::new(&mut l_stores, &mut md_cache);
    let tree = crate::legion_with_refs::tree_sitter_parse(text.as_bytes());
    let l_id = gen_
        .generate_file(b"", text.as_bytes(), tree.walk())
        .local
        .compressed_node;

    let sexp = hyperast::nodes::SexpSerializer::new(&stores, id).to_string();
    let l_sexp = hyperast::nodes::SexpSerializer::new(&l_stores, l_id).to_string();
    assert_eq!(sexp, l_sexp);

    let n = stores.resolve(&id);
    let l_n = l_stores.resolve(&l_id);
    assert_eq!(n.size(), l_n.size());
    assert_eq!(n.height(), l_n.height());
    use hyperast::hashed::SyntaxNodeHashsKinds::*;
    for k in [Struct, Label, Syntax] {
        assert_eq!(n.hash(k), l_n.hash(k));
    }
}

parametrized_test! { test_same_as_legion, text => {
        compare_with_legion(text);
    },
    CASE_1,
    CASE_2,
    CASE_3,
    CASE_4,
    CASE_5,
    CASE_6,
    CASE_7,
    CASE_8,
    CASE_9,
    CASE_10,
    CASE_11,
    CASE_12,
    CASE_13,
    CASE_14,
    CASE_15,
    CASE_16,
    CASE_17,
    CASE_18,
    CASE_19,
    CASE_20,
}

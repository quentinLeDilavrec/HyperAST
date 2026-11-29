//! Tests of [`NodeStoreExt`] for [`JavaTreeGen`]: nodes rebuilt from their parts
//! must be the same as the ones built by the generator.

use hyperast::store::SimpleStores;
use hyperast::store::nodes::legion::{HashedNodeRef, NodeIdentifier};
use hyperast::types::{HyperAST, HyperType, Labeled, NodeStoreExt, WithChildren};

use crate::TStore;
use crate::legion_with_refs::{JavaTreeGen, MDCache, tree_sitter_parse};

type Stores = SimpleStores<TStore>;

const CODE: &str = r#"package a.b;

import java.util.List;

/**
 * A multi-line
 * comment.
 */
@Deprecated
public class A<T extends Number> extends B implements C {
    private final int x = 42; // trailing comment
    static String s = "a string\nwith an escape";

    A(int x) { this.x = x; }

    <U> List<U> m(List<? super T> l, final long... ls) throws Exception {
        for (int i = 0; i < 10; i++) {
            if (i % 2 == 0) { continue; } else { l.add(null); }
        }
        Runnable r = () -> System.out.println("hi");
        switch (x) {
            case 1: return null;
            default: break;
        }
        try { throw new Exception(); } catch (Exception e) { } finally { }
        return new java.util.ArrayList<U>();
    }

    interface I { void f(); }
    enum E { X, Y }
}
"#;

fn parse<'a>(stores: &'a mut Stores, md_cache: &'a mut MDCache, text: &'a str) -> NodeIdentifier {
    let mut gen_ = JavaTreeGen::new(stores, md_cache);
    let tree = tree_sitter_parse(text.as_bytes());
    gen_.generate_file(b"", text.as_bytes(), tree.walk())
        .local
        .compressed_node
}

/// all the nodes of the tree, pre-order
fn nodes(
    gen_: &impl NodeStoreExt<HashedNodeRef<'static>>,
    root: NodeIdentifier,
) -> Vec<NodeIdentifier> {
    let mut r = vec![];
    let mut stack = vec![root];
    while let Some(n) = stack.pop() {
        r.push(n);
        stack.extend(gen_.children_of(&n).into_iter().rev());
    }
    r
}

#[test]
fn rebuilding_a_node_gives_the_same_node() {
    let mut stores = Stores::default();
    let mut md_cache = MDCache::default();
    let root = parse(&mut stores, &mut md_cache, CODE);
    let mut gen_ = JavaTreeGen::new(&mut stores, &mut md_cache);

    let all = nodes(&gen_, root);
    assert!(all.len() > 200, "{}", all.len());
    let mut with_roles = 0;
    for n in all {
        let cs = gen_.children_of(&n);
        if !cs.is_empty() {
            with_roles += 1;
        }
        let rebuilt = gen_.build_then_insert(n, None, None, cs);
        assert!(rebuilt == n, "rebuilt {:?} is not the same node", n);
    }
    assert!(with_roles > 50);
}

#[test]
fn type_and_label_are_the_ones_of_the_node() {
    let mut stores = Stores::default();
    let mut md_cache = MDCache::default();
    let root = parse(&mut stores, &mut md_cache, "class A { int x; }");
    let gen_ = JavaTreeGen::new(&mut stores, &mut md_cache);
    use hyperast::types::LabelStore;

    let t = gen_.stores.resolve_type(&root).e();
    assert_eq!(crate::Type::Program, t);

    // the label of a file is its name, empty here
    assert_eq!("", {
        let n = gen_.stores.node_store.resolve(root);
        gen_.stores.label_store.resolve(n.try_get_label().unwrap())
    },);

    let nodes = nodes(&gen_, root);
    let id = nodes
        .into_iter()
        .find(|n| {
            let t = gen_.stores.resolve_type(n).e();
            let n = gen_.stores.node_store.resolve(*n);
            t == crate::Type::Identifier && n.try_get_label().is_some()
        })
        .unwrap();
    let n = gen_.stores.node_store.resolve(id);
    let l = gen_.stores.label_store.resolve(n.try_get_label().unwrap());
    assert_eq!("A", l);
}

/// Changing a label then changing it back gives the original tree.
#[test]
fn update_then_revert() {
    let mut stores = Stores::default();
    let mut md_cache = MDCache::default();
    let a = parse(&mut stores, &mut md_cache, "class A { int x; }");
    let b = parse(&mut stores, &mut md_cache, "class B { int x; }");
    assert_ne!(a, b);
    let mut gen_ = JavaTreeGen::new(&mut stores, &mut md_cache);

    use hyperast::types::LabelStore;
    let label_a = gen_.stores.label_store.get_or_insert("A");
    let label_b = gen_.stores.label_store.get_or_insert("B");
    // path to the identifier of the class: Program/ClassDeclaration/Identifier
    let path = path_to_class_identifier(&gen_, a);
    let renamed = replace_label(&mut gen_, a, &path, label_b);
    assert!(renamed == b, "renaming A to B gives the tree of B");
    let back = replace_label(&mut gen_, renamed, &path, label_a);
    assert!(back == a);
}

fn path_to_class_identifier<S: HyperAST, More>(
    gen_: &JavaTreeGen<TStore, S, More>,
    root: S::IdN,
) -> Vec<usize> {
    // depth first search of the first labeled identifier, with its path
    fn find<S: HyperAST, More>(
        gen_: &JavaTreeGen<TStore, S, More>,
        n: S::IdN,
        path: &mut Vec<usize>,
    ) -> bool {
        let t = gen_.stores.resolve_type(&n);
        use hyperast::types::NodeStore;
        // HyperType::generic_eq(&self, other)
        let n = gen_.stores.node_store().resolve(&n);
        if t.generic_eq(crate::Type::Identifier.as_static()) && n.try_get_label().is_some() {
            return true;
        }
        for (i, c) in n.children().unwrap().enumerate() {
            path.push(i);
            if find(gen_, c, path) {
                return true;
            }
            path.pop();
        }
        false
    }
    let mut path = vec![];
    assert!(find(gen_, root, &mut path), "no identifier");
    path
}

fn replace_label(
    gen_: &mut impl NodeStoreExt<HashedNodeRef<'static>>,
    node: NodeIdentifier,
    path: &[usize],
    new: hyperast::store::defaults::LabelIdentifier,
) -> NodeIdentifier {
    let mut cs = gen_.children_of(&node);
    match path.split_first() {
        None => gen_.build_then_insert(node, None, Some(Some(new)), cs),
        Some((i, rest)) => {
            cs[*i] = replace_label(gen_, cs[*i], rest, new);
            gen_.build_then_insert(node, None, None, cs)
        }
    }
}

//! Apply edit scripts on trees built by the java generator.
//!
//! The trees are built with spaces, and the diff is computed on them, thus the paths of the actions
//! are valid on the stored trees.
//! The nodes of the store are deduplicated, so the result of the application is the target tree
//! iff it is the same node as the one built from the target code.

use hyperast::store::SimpleStores;
use hyperast::store::defaults::{LabelIdentifier, NodeIdentifier};
use hyperast::store::nodes::legion::HashedNodeRef;
use hyperast::types::{NodeStoreExt, WithChildren};
use hyperast_gen_ts_java::TStore;
use hyperast_gen_ts_java::legion_with_refs::{JavaTreeGen, MDCache, tree_sitter_parse};

use crate::actions::Actions;
use crate::actions::action_vec::{ActionsVec, apply_action, apply_actions};
use crate::actions::script_generator_paths::{Act, ApplicablePath, SimpleAction};
use crate::tree::tree_path::CompressedTreePath;

type Stores = SimpleStores<TStore>;
type P = CompressedTreePath<u16>;
type Action = SimpleAction<LabelIdentifier, P, NodeIdentifier>;

struct Env {
    stores: Stores,
    md_cache: MDCache,
}

impl Env {
    fn new() -> Self {
        Self {
            stores: Stores::default(),
            md_cache: MDCache::default(),
        }
    }

    fn parse(&mut self, code: &str) -> NodeIdentifier {
        let mut java_tree_gen = JavaTreeGen::new(&mut self.stores, &mut self.md_cache);
        let tree = tree_sitter_parse(code.as_bytes());
        assert!(!tree.root_node().has_error(), "invalid java code:\n{code}");
        let file = java_tree_gen.generate_file(b"", code.as_bytes(), tree.walk());
        file.local.compressed_node
    }

    fn apply(&mut self, src: NodeIdentifier, actions: Vec<Action>) -> NodeIdentifier {
        let mut java_tree_gen = JavaTreeGen::new(&mut self.stores, &mut self.md_cache);
        let mut roots = vec![src];
        apply_actions::<HashedNodeRef<'_>, _, _>(
            ActionsVec(actions),
            &mut roots,
            &mut java_tree_gen,
        );
        *roots.last().unwrap()
    }

    fn label(&mut self, l: &str) -> LabelIdentifier {
        hyperast::types::LabelStore::get_or_insert(&mut self.stores.label_store, l)
    }

    fn text(&self, n: NodeIdentifier) -> String {
        use hyperast::nodes::TextSerializer;
        TextSerializer::new(&self.stores, n).to_string()
    }

    /// check that the result of the application is the tree of `dst_code`
    #[track_caller]
    fn assert_is(&self, result: NodeIdentifier, dst: NodeIdentifier) {
        assert!(
            result == dst,
            "applying the actions does not give the target tree\nresult:\n{}\nexpected:\n{}",
            self.text(result),
            self.text(dst),
        );
    }
}

macro_rules! diff_then_apply {
    ($algo:path, $src:expr, $dst:expr) => {{
        let (src_code, dst_code): (&str, &str) = ($src, $dst);
        let mut env = Env::new();
        let src = env.parse(src_code);
        let dst = env.parse(dst_code);
        let actions: Option<ActionsVec<Action>> = {
            let diff = $algo(&env.stores, &src, &dst);
            diff.actions
        };
        let actions = actions.expect("the diff should compute actions");
        let n = actions.len();
        let result = env.apply(src, actions.0);
        env.assert_is(result, dst);
        n
    }};
}

/// check the cases with some algorithms
macro_rules! cases {
    ($($name:ident: $src:expr => $dst:expr;)*) => {
        mod gumtree_simple {
            use super::*;
            $(
                #[test]
                fn $name() {
                    diff_then_apply!(crate::algorithms::gumtree_simple::diff, $src, $dst);
                }
            )*
        }
        mod gumtree {
            use super::*;
            $(
                #[test]
                fn $name() {
                    diff_then_apply!(crate::algorithms::gumtree::diff, $src, $dst);
                }
            )*
        }
        mod gumtree_stable {
            use super::*;
            $(
                #[test]
                fn $name() {
                    diff_then_apply!(crate::algorithms::gumtree_stable::diff, $src, $dst);
                }
            )*
        }
        mod gumtree_hybrid {
            use super::*;
            $(
                #[test]
                fn $name() {
                    diff_then_apply!(crate::algorithms::gumtree_hybrid::diff, $src, $dst);
                }
            )*
        }
        mod change_distiller {
            use super::*;
            $(
                #[test]
                fn $name() {
                    diff_then_apply!(crate::algorithms::change_distiller::diff, $src, $dst);
                }
            )*
        }
        mod gumtree_stable_hybrid_lazy {
            use super::*;
            $(
                #[test]
                fn $name() {
                    diff_then_apply!(
                        crate::algorithms::gumtree_stable_hybrid_lazy::diff,
                        $src,
                        $dst
                    );
                }
            )*
        }
    };
}

cases! {
    identical:
        "class A { int f() { return 1; } }" =>
        "class A { int f() { return 1; } }";
    rename_class:
        "class A { }" =>
        "class B { }";
    rename_method_and_variable:
        "class A { int f(int x) { int y = x; return y; } }" =>
        "class A { int g(int x) { int z = x; return z; } }";
    change_literal:
        "class A { int f() { return 1; } }" =>
        "class A { int f() { return 42; } }";
    add_field:
        "class A { int x; }" =>
        "class A { int x; int y; }";
    add_method:
        "class A {\n    int f() { return 1; }\n}\n" =>
        "class A {\n    int f() { return 1; }\n\n    int g() { return 2; }\n}\n";
    delete_method:
        "class A {\n    int f() { return 1; }\n\n    int g() { return 2; }\n}\n" =>
        "class A {\n    int f() { return 1; }\n}\n";
    add_statement:
        "class A { void f() { a(); c(); } }" =>
        "class A { void f() { a(); b(); c(); } }";
    delete_statement:
        "class A { void f() { a(); b(); c(); } }" =>
        "class A { void f() { a(); c(); } }";
    swap_statements:
        "class A { void f() { a(); b(); c(); } }" =>
        "class A { void f() { c(); b(); a(); } }";
    swap_methods:
        "class A { void f() { x(); } void g() { y(); } }" =>
        "class A { void g() { y(); } void f() { x(); } }";
    move_statement_into_block:
        "class A { void f() { a(); if (c) { b(); } } }" =>
        "class A { void f() { if (c) { a(); b(); } } }";
    wrap_in_condition:
        "class A { void f() { a(); b(); } }" =>
        "class A { void f() { if (c) { a(); b(); } } }";
    unwrap_condition:
        "class A { void f() { if (c) { a(); b(); } } }" =>
        "class A { void f() { a(); b(); } }";
    change_condition:
        "class A { void f() { if (a && b) { c(); } else { d(); } } }" =>
        "class A { void f() { if (a || b) { c(); } else { e(); } } }";
    change_spaces_only:
        "class A {\n    int f() { return 1; }\n}\n" =>
        "class A {\n\n        int f() {\n  return 1;\n }\n}\n";
    change_comment:
        "class A {\n    // a comment\n    int x;\n}\n" =>
        "class A {\n    // another\n    // comment\n    int x;\n}\n";
    change_types_and_modifiers:
        "class A { private int x; }" =>
        "class A { public static long x; }";
    add_parameter_and_argument:
        "class A { void f(int a) { g(a); } }" =>
        "class A { void f(int a, String b) { g(a, b); } }";
    nested_classes:
        "class A { class B { int x; } }" =>
        "class A { class C { int x; int y; } void f() { } }";
    imports_and_package:
        "package a;\nimport b.C;\nclass A { }\n" =>
        "package a.d;\nimport b.C;\nimport e.F;\nclass A { }\n";
    unrelated_files:
        "class A { int x; void f() { a(); } }" =>
        "interface I { String g(int a, int b); enum E { X, Y } }";
    from_empty_class:
        "class A { }" =>
        "class A {\n    private final int x = 3;\n\n    A(int x) { }\n\n    int f() {\n        for (int i = 0; i < x; i++) { g(i); }\n        return x;\n    }\n}\n";
    to_empty_class:
        "class A {\n    private final int x = 3;\n\n    A(int x) { }\n\n    int f() {\n        for (int i = 0; i < x; i++) { g(i); }\n        return x;\n    }\n}\n" =>
        "class A { }";
}

/// Applying the actions of the diff of a tree with itself changes nothing.
#[test]
fn no_actions_when_identical() {
    let n = diff_then_apply!(
        crate::algorithms::gumtree_simple::diff,
        "class A { int f() { return 1; } }",
        "class A { int f() { return 1; } }"
    );
    assert_eq!(n, 0);
}

/// One action at a time, the intermediate trees are valid trees of the store,
/// and the code of the tree follows each edit.
#[test]
fn step_by_step() {
    let mut env = Env::new();
    let src = env.parse("class A { void f() { a(); b(); } }");
    let dst = env.parse("class B { void f() { b(); c(); } }");
    let actions: Option<ActionsVec<Action>> = {
        let diff = crate::algorithms::gumtree_simple::diff(&env.stores, &src, &dst);
        diff.actions
    };
    let actions = actions.unwrap();
    assert!(actions.len() > 1);
    let mut java_tree_gen = JavaTreeGen::new(&mut env.stores, &mut env.md_cache);
    let mut roots = vec![src];
    let mut texts = vec![];
    for a in actions.iter() {
        apply_action::<HashedNodeRef<'_>, _, _>(a, &mut roots, &mut java_tree_gen);
        use hyperast::nodes::TextSerializer;
        let t = TextSerializer::new(&*java_tree_gen.stores, *roots.last().unwrap()).to_string();
        texts.push(t);
    }
    assert_eq!(texts.last().unwrap(), "class B { void f() { b(); c(); } }");
    // each step changes the tree
    assert!(texts.windows(2).all(|w| w[0] != w[1]), "{texts:#?}");
    env.assert_is(*roots.last().unwrap(), dst);
}

// # Hand written actions
//
// `class A { }` is: file / statement / declaration / class_declaration / `class`, ` `, `A`, ` `, class_body
// where class_body is `{`, ` `, `}` and a method is `void f() { }`.

/// path from the root (index of the root, then offsets) to the body of the class
const BODY: [u16; 5] = [0, 0, 0, 0, 4];
/// path to the identifier of the class
const NAME: [u16; 5] = [0, 0, 0, 0, 2];

fn path(prefix: &[u16], more: &[u16]) -> Vec<u16> {
    let mut p = prefix.to_vec();
    p.extend_from_slice(more);
    p
}

fn applicable(p: P, q: P) -> ApplicablePath<P> {
    ApplicablePath { ori: p, mid: q }
}

fn delete(at: &[u16]) -> Action {
    Action {
        path: applicable(at.to_vec().into(), at.to_vec().into()),
        action: Act::Delete {},
    }
}

fn insert(sub: NodeIdentifier, at: &[u16]) -> Action {
    Action {
        path: applicable(at.to_vec().into(), at.to_vec().into()),
        action: Act::Insert { sub },
    }
}

fn update(new: LabelIdentifier, at: &[u16]) -> Action {
    let before = applicable(at.to_vec().into(), at.to_vec().into());
    Action {
        path: applicable(at.to_vec().into(), at.to_vec().into()),
        action: Act::Update { new, before },
    }
}

/// the destination is relative to the tree without the moved node
fn mov(from: &[u16], to: &[u16]) -> Action {
    Action {
        path: applicable(to.to_vec().into(), to.to_vec().into()),
        action: Act::Move {
            from: applicable(from.to_vec().into(), from.to_vec().into()),
        },
    }
}

impl Env {
    fn child(&mut self, root: NodeIdentifier, path: &[u16]) -> NodeIdentifier {
        let g = JavaTreeGen::new(&mut self.stores, &mut self.md_cache);
        // skip the index of the root
        path[1..].iter().fold(root, |n, i| {
            NodeStoreExt::<HashedNodeRef<'_>>::children_of(&g, &n)[*i as usize]
        })
    }
}

#[test]
fn update_identifier() {
    let mut env = Env::new();
    let src = env.parse("class A { }");
    let dst = env.parse("class B { }");
    let b = env.label("B");
    let result = env.apply(src, vec![update(b, &NAME)]);
    env.assert_is(result, dst);
}

#[test]
fn update_then_update_back() {
    let mut env = Env::new();
    let src = env.parse("class A { }");
    let b = env.label("B");
    let a = env.label("A");
    let result = env.apply(src, vec![update(b, &NAME), update(a, &NAME)]);
    env.assert_is(result, src);
}

#[test]
fn delete_members() {
    let mut env = Env::new();
    // body: `{`, ` `, `int x;`, ` `, `}`
    let src = env.parse("class A { int x; }");
    let dst = env.parse("class A { }");
    let result = env.apply(
        src,
        vec![delete(&path(&BODY, &[2])), delete(&path(&BODY, &[2]))],
    );
    env.assert_is(result, dst);
}

#[test]
fn insert_leaves() {
    let mut env = Env::new();
    // an empty declaration is a leaf without label, and its length is not derivable
    let src = env.parse("class A { }");
    let dst = env.parse("class A { ; }");
    let semi = env.child(dst, &path(&BODY, &[2]));
    let space = env.child(dst, &path(&BODY, &[3]));
    let result = env.apply(
        src,
        vec![
            insert(semi, &path(&BODY, &[2])),
            insert(space, &path(&BODY, &[3])),
        ],
    );
    env.assert_is(result, dst);
}

#[test]
fn move_members() {
    let mut env = Env::new();
    // body: `{`, ` `, f, ` `, g, ` `, `}`
    let src = env.parse("class A { void f() { } void g() { } }");
    let dst = env.parse("class A { void g() { } void f() { } }");
    let result = env.apply(
        src,
        vec![
            mov(&path(&BODY, &[4]), &path(&BODY, &[2])),
            mov(&path(&BODY, &[4]), &path(&BODY, &[3])),
        ],
    );
    env.assert_is(result, dst);
}

/// The previous version of the tree is still there, and valid.
#[test]
fn source_tree_is_unchanged() {
    let mut env = Env::new();
    let src = env.parse("class A { void f() { } void g() { } }");
    let before = env.text(src);
    let b = env.label("B");
    let result = env.apply(src, vec![update(b, &NAME), delete(&path(&BODY, &[2]))]);
    assert_ne!(result, src);
    assert_eq!(env.text(src), before);
    assert_eq!(env.text(result), "class B {  void g() { } }");
}

/// Metrics are the ones of a tree built from code, e.g., the number of nodes and lines.
#[test]
fn metrics_are_consistent() {
    use hyperast::types::WithStats;
    let mut env = Env::new();
    let src = env.parse("class A {\n  int x;\n}\n");
    let dst = env.parse("class A {\n  int x;\n  int y;\n}\n");
    let mut diff_actions: Option<ActionsVec<Action>> = None;
    {
        let diff = crate::algorithms::gumtree_simple::diff(&env.stores, &src, &dst);
        diff_actions = diff.actions.or(diff_actions);
    }
    let result = env.apply(src, diff_actions.unwrap().0);
    env.assert_is(result, dst);
    let (r, d) = (
        hyperast::types::NodeStore::resolve(&env.stores.node_store, &result),
        hyperast::types::NodeStore::resolve(&env.stores.node_store, &dst),
    );
    assert_eq!(r.size(), d.size());
    assert_eq!(r.height(), d.height());
    assert_eq!(r.line_count(), d.line_count());
    assert_eq!(r.line_count(), 4);
}

/// Rebuilding any node out of its parts gives back the same node.
/// It shows that metrics, hashes and metadata are computed as when parsing.
#[test]
fn rebuilding_every_node_is_identity() {
    let code = r#"package a.b;

import java.util.List;

/** doc
 * comment */
@Deprecated
public class A<T extends Number> extends B implements C {
    private final int x = 42; // trailing
    static String s = "a string\nwith an escape";

    A(int x) { this.x = x; }

    <U> List<U> m(List<? super T> l, final long... ls) throws Exception {
        for (int i = 0; i < 10; i++) {
            if (i % 2 == 0) { continue; } else { l.add(null); }
        }
        Runnable r = () -> System.out.println("hi");
        switch (x) { case 1: return null; default: break; }
        try { throw new Exception(); } catch (Exception e) { } finally { }
        return new java.util.ArrayList<U>();
    }

    interface I { void f(); }
    enum E { X, Y }
}
"#;
    let mut env = Env::new();
    let root = env.parse(code);
    let mut java_tree_gen = JavaTreeGen::new(&mut env.stores, &mut env.md_cache);
    let mut stack = vec![root];
    let mut count = 0;
    while let Some(id) = stack.pop() {
        let node = java_tree_gen.stores.node_store.resolve(id);
        let cs = node.children().map_or_else(Vec::new, |cs| cs.collect());
        stack.extend(cs.iter().copied());
        let rebuilt = java_tree_gen.build_then_insert(id, None, None, cs);
        assert!(rebuilt == id, "rebuilding {id:?} gives another node");
        count += 1;
    }
    assert!(count > 200, "{count}");
}

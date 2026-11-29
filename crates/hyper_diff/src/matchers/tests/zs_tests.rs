use hyperast::test_utils::simple_tree::{DisplayTree, vpair_to_stores};
use hyperast::types::LabelStore;

use crate::decompressed_tree_store::{ShallowDecompressedTreeStore, SimpleZsTree};
use crate::mappings::{DefaultMappingStore, MappingStore};
use crate::matchers::{Decompressible, optimal::zs::ZsMatcher};
use crate::tests::examples::{example_gt_java_code, example_gt_slides, example_zs_paper};

#[test]
fn test_zs_paper_for_initial_layout() {
    let (stores, ..) = vpair_to_stores(example_zs_paper());
    // label ids start at 1 (0 is not a valid id), each distinct label is interned once
    for l in ["f", "d", "q", "c", "b", "e", "a"] {
        let id = stores.get(l).unwrap_or_else(|| panic!("missing label {l}"));
        assert_ne!(id, 0);
        assert_eq!(stores.resolve(&id), l);
    }
}

#[test]
fn test_with_custom_example() {
    let (stores, src, dst) = vpair_to_stores(example_gt_java_code());
    // assert_eq!(label_store.resolve(&0).to_owned(), b"");
    let label_store = &stores.label_store;
    let node_store = &stores.node_store;
    println!(
        "src tree:\n{:?}",
        DisplayTree::new(label_store, node_store, src)
    );
    println!(
        "dst tree:\n{:?}",
        DisplayTree::new(label_store, node_store, dst)
    );

    let mapper =
        ZsMatcher::<DefaultMappingStore<u16>, Decompressible<_, SimpleZsTree<_, u16>>>::matchh(
            &stores, src, dst,
        );
    let ZsMatcher {
        src_arena,
        dst_arena,
        mappings,
        ..
    } = mapper;
    let src = &src_arena.root();
    let dst = &dst_arena.root();
    assert_eq!(6, mappings.src_to_dst.iter().filter(|x| **x != 0).count());
    println!(
        "{}",
        mappings.display(
            &|src: u16| src_arena.original(&src).to_string(),
            &|dst: u16| dst_arena.original(&dst).to_string()
        )
    );
    println!(
        "src:{} dst:{}",
        src_arena.original(src),
        dst_arena.original(dst),
    );
    println!(
        "[0]:{} [0]:{}",
        src_arena.original(&src_arena.child(src, &[0])),
        dst_arena.original(&dst_arena.child(dst, &[0])),
    );
    assert!(mappings.has(
        &(src_arena.child(src, &[0])),
        &(dst_arena.child(dst, &[0, 0]))
    ));
    assert!(mappings.has(&src_arena.child(src, &[1]), &dst_arena.child(dst, &[0, 1])));
    assert!(mappings.has(
        &src_arena.child(src, &[1, 0]),
        &dst_arena.child(dst, &[0, 1, 0])
    ));
    assert!(mappings.has(
        &src_arena.child(src, &[1, 2]),
        &dst_arena.child(dst, &[0, 1, 2])
    ));
    assert!(mappings.has(
        &src_arena.child(src, &[1, 3]),
        &dst_arena.child(dst, &[0, 1, 3])
    ));
}
#[test]
fn test_with_custom_example2() {
    let (stores, src, dst) = vpair_to_stores(example_gt_java_code());
    // assert_eq!(label_store.resolve(&0).to_owned(), b"");

    let mapper =
        ZsMatcher::<DefaultMappingStore<u16>, Decompressible<_, SimpleZsTree<_, u16>>>::matchh(
            &stores, src, dst,
        );
    let ZsMatcher {
        src_arena,
        dst_arena,
        mappings,
    } = mapper;
    let src = &src_arena.root();
    let dst = &dst_arena.root();
    assert_eq!(6, mappings.src_to_dst.iter().filter(|x| **x != 0).count());
    assert!(mappings.has(&src_arena.child(src, &[0]), &dst_arena.child(dst, &[0, 0])));
    assert!(mappings.has(&src_arena.child(src, &[1]), &dst_arena.child(dst, &[0, 1])));
    assert!(mappings.has(
        &src_arena.child(src, &[1, 0]),
        &dst_arena.child(dst, &[0, 1, 0])
    ));
    assert!(mappings.has(
        &src_arena.child(src, &[1, 2]),
        &dst_arena.child(dst, &[0, 1, 2])
    ));
    assert!(mappings.has(
        &src_arena.child(src, &[1, 3]),
        &dst_arena.child(dst, &[0, 1, 3])
    ));
}

#[test]
fn test_with_slide_example() {
    let (stores, src, dst) = vpair_to_stores(example_gt_slides());
    // assert_eq!(label_store.resolve(&0).to_owned(), b"");

    let mapper =
        ZsMatcher::<DefaultMappingStore<u16>, Decompressible<_, SimpleZsTree<_, u16>>>::matchh(
            &stores, src, dst,
        );
    let ZsMatcher {
        src_arena,
        dst_arena,
        mappings,
        ..
    } = mapper;
    let src = &src_arena.root();
    let dst = &dst_arena.root();
    assert_eq!(5, mappings.src_to_dst.iter().filter(|x| **x != 0).count());
    assert!(mappings.has(src, dst));
    assert!(mappings.has(&src_arena.child(src, &[0, 0]), &dst_arena.child(dst, &[0])));
    assert!(mappings.has(
        &src_arena.child(src, &[0, 0, 0]),
        &dst_arena.child(dst, &[0, 0])
    ));
    assert!(mappings.has(
        &src_arena.child(src, &[0, 1]),
        &dst_arena.child(dst, &[1, 0])
    ));
    assert!(mappings.has(&src_arena.child(src, &[0, 2]), &dst_arena.child(dst, &[2])));
}

#[test]
fn test_with_slide_example2() {
    let (stores, src, dst) = vpair_to_stores(example_gt_slides());
    // assert_eq!(label_store.resolve(&0).to_owned(), b"");

    let mapper =
        ZsMatcher::<DefaultMappingStore<u16>, Decompressible<_, SimpleZsTree<_, u16>>>::matchh(
            &stores, src, dst,
        );
    let ZsMatcher {
        src_arena,
        dst_arena,
        mappings,
        ..
    } = mapper;
    let src = &src_arena.root();
    let dst = &dst_arena.root();
    assert_eq!(5, mappings.src_to_dst.iter().filter(|x| **x != 0).count());
    assert!(mappings.has(src, dst));
    assert!(mappings.has(&src_arena.child(src, &[0, 0]), &dst_arena.child(dst, &[0])));
    assert!(mappings.has(
        &src_arena.child(src, &[0, 0, 0]),
        &dst_arena.child(dst, &[0, 0])
    ));
    assert!(mappings.has(
        &src_arena.child(src, &[0, 1]),
        &dst_arena.child(dst, &[1, 0])
    ));
    assert!(mappings.has(&src_arena.child(src, &[0, 2]), &dst_arena.child(dst, &[2])));
}

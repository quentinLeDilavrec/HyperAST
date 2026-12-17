//! Construction of the Java files of a commit in the different node store backends.
//!
//! This only exercises the git side (traversing the tree of a commit, reading blobs)
//! and the per-file generators, directory subtrees are deliberately **not** built.
//! It is the part of `construction_runtime` that is independent of the `RepositoryProcessor`
//! and of the directory/build system processing, a first step to modularize `hyperast_vcs_git`.
//!
//! Groups:
//! - `Git/read`: walking the tree of the commit and reading the blobs of the Java files.
//! - `Files/<backend>`: constructing one subtree per file, each file in a fresh generator
//!   (as the pipeline does) sharing the stores. The parsing is done beforehand.
//!
//! The input is selected with environment variables (defaults to the repository the other benchmarks use):
//! - `HYPERAST_BENCH_REPO_PATH`: path of a local git repository,
//! - `HYPERAST_BENCH_COMMIT`: revision to process (default `HEAD` with a path,
//!   the pinned commit otherwise).
use std::hint::black_box;

use criterion::{BatchSize, Criterion, Throughput, criterion_group, criterion_main};
use git2::{ObjectType, Repository, TreeWalkMode, TreeWalkResult};

use hyperast_gen_ts_java::TStore;

struct JavaFile {
    name: String,
    text: Vec<u8>,
}

fn open() -> (Repository, String) {
    match std::env::var("HYPERAST_BENCH_REPO_PATH") {
        Ok(path) => {
            let rev = std::env::var("HYPERAST_BENCH_COMMIT").unwrap_or("HEAD".into());
            (Repository::open(path).expect("a git repository"), rev)
        }
        Err(_) => {
            let repo = hyperast_vcs_git::git::Forge::Github.repo("INRIA", "spoon");
            let rev = std::env::var("HYPERAST_BENCH_COMMIT")
                .unwrap_or("56e12a0c0e0e69ea70863011b4f4ca3305e0542b".into());
            (repo.nofetch(), rev)
        }
    }
}

/// The git side: traverse the tree of the commit, and read the blobs of the Java files.
fn read_java_files(repo: &Repository, rev: &str) -> Vec<JavaFile> {
    let commit = repo.revparse_single(rev).unwrap().peel_to_commit().unwrap();
    let tree = commit.tree().unwrap();
    let mut files = vec![];
    tree.walk(TreeWalkMode::PreOrder, |_, entry| {
        if entry.kind() != Some(ObjectType::Blob) {
            return TreeWalkResult::Ok;
        }
        let Some(name) = entry.name().filter(|n| n.ends_with(".java")) else {
            return TreeWalkResult::Ok;
        };
        let blob = repo.find_blob(entry.id()).unwrap();
        files.push(JavaFile {
            name: name.to_string(),
            text: blob.content().to_vec(),
        });
        TreeWalkResult::Ok
    })
    .unwrap();
    files
}

/// `HYPERAST_BENCH_ONLY=name1,name2` only builds (and times) these backends, plus `legion_with_refs`
/// that is the reference of the node counts. Everything runs when it is not set.
fn selected(name: &str) -> bool {
    std::env::var("HYPERAST_BENCH_ONLY").map_or(true, |v| v.split(',').any(|x| x == name))
}

/// Defines the benchmark of a backend from its java generator module and stores type.
macro_rules! backend {
    ($fn:ident, $gen:ident, $stores:ty, $name:expr) => {
        fn $fn(
            c: &mut Criterion,
            files: &[JavaFile],
            trees: &[tree_sitter::Tree],
            bytes: u64,
            expected: Option<usize>,
        ) -> usize {
            use hyperast_gen_ts_java::$gen::JavaTreeGen;
            if expected.is_some() && !selected($name) {
                return 0;
            }
            // Sanity check, outside of the measurement: all backends must deduplicate the same way.
            let nodes_count = {
                let (mut stores, mut md_cache) = (<$stores>::default(), Default::default());
                for (f, t) in files.iter().zip(trees) {
                    let mut gen_ = JavaTreeGen::new(&mut stores, &mut md_cache);
                    gen_.generate_file(f.name.as_bytes(), &f.text, t.walk());
                }
                stores.node_store.inner.len()
            };
            eprintln!("{}: {} unique nodes", $name, nodes_count);
            if let Some(expected) = expected {
                assert_eq!(
                    nodes_count, expected,
                    "{} does not deduplicate like legion",
                    $name
                );
            }
            let mut group = c.benchmark_group(format!("Files/{}", $name));
            group.sample_size(10);
            group.throughput(Throughput::Bytes(bytes));
            group.bench_function("construct", |b| {
                b.iter_batched(
                    || (<$stores>::default(), Default::default()),
                    |(mut stores, mut md_cache)| {
                        let mut size = 0;
                        for (f, t) in files.iter().zip(trees) {
                            let mut gen_ = JavaTreeGen::new(&mut stores, &mut md_cache);
                            let n = gen_.generate_file(f.name.as_bytes(), &f.text, t.walk());
                            size += n.local.metrics.size;
                        }
                        // the stores are returned, they are dropped outside of the measurement
                        (black_box(size), stores, md_cache)
                    },
                    BatchSize::PerIteration,
                )
            });
            group.finish();
            nodes_count
        }
    };
}

backend!(
    bench_legion,
    legion_with_refs,
    hyperast::store::SimpleStores<TStore>,
    "legion_with_refs"
);
backend!(
    bench_bevy,
    bevy,
    hyperast_gen_ts_java::bevy::SimpleStores<TStore>,
    "bevy"
);
backend!(
    bench_hecs,
    hecs,
    hyperast_gen_ts_java::hecs::SimpleStores<TStore>,
    "hecs"
);
backend!(
    bench_boxed,
    boxed,
    hyperast_gen_ts_java::boxed::SimpleStores<TStore>,
    "boxed"
);

/// `legion_ts_simp`, the generic tree-sitter generator (no metadata cache, bare extra).
fn bench_legion_ts_simp(
    c: &mut Criterion,
    files: &[JavaFile],
    trees: &[tree_sitter::Tree],
    bytes: u64,
) {
    use hyperast_gen_ts_java::legion_ts_simp::JavaTreeGen;
    let mut group = c.benchmark_group("Files/legion_ts_simp");
    group.sample_size(10);
    group.throughput(Throughput::Bytes(bytes));
    group.bench_function("construct", |b| {
        b.iter_batched(
            hyperast::store::SimpleStores::<TStore>::default,
            |mut stores| {
                let mut size = 0;
                for (f, t) in files.iter().zip(trees) {
                    let mut gen_ = JavaTreeGen::bare(&mut stores);
                    let n = gen_.generate_file(f.name.as_bytes(), &f.text, t.walk());
                    size += n.local.metrics.size;
                }
                (black_box(size), stores)
            },
            BatchSize::PerIteration,
        )
    });
    group.finish();
}

macro_rules! append_policy {
    ($fn:ident, $p:ty, $name:literal) => {
        backend!(
            $fn,
            append_only,
            hyperast_gen_ts_java::append_only::SimpleStores<TStore, $p>,
            $name
        );
    };
}
use hyperast::store::nodes::append_only::storage as policy;
append_policy!(bench_append_vec, policy::VecPolicy, "append_only/vec");
append_policy!(bench_append_raw, policy::RawPolicy, "append_only/raw");
append_policy!(
    bench_append_packed,
    policy::PackedPolicy,
    "append_only/packed"
);
append_policy!(bench_append_plain, policy::PlainPolicy, "append_only/plain");
append_policy!(
    bench_append_interleaved,
    policy::InterleavedPolicy,
    "append_only/interleaved"
);
append_policy!(
    bench_append_vec_by_height,
    policy::ByHeight<policy::VecPolicy>,
    "append_only/vec+by_height"
);
append_policy!(
    bench_append_raw_by_height,
    policy::ByHeight<policy::RawPolicy>,
    "append_only/raw+by_height"
);
append_policy!(
    bench_append_vec_dedup_by_height,
    policy::DedupByHeight<policy::VecPolicy>,
    "append_only/vec+dedup_by_height"
);
append_policy!(
    bench_append_vec_both_by_height,
    policy::BothByHeight<policy::VecPolicy>,
    "append_only/vec+both_by_height"
);
append_policy!(
    bench_append_vec_both_cap8,
    policy::BothByHeight<policy::VecPolicy, 8>,
    "append_only/vec+both_by_height<=8"
);
append_policy!(
    bench_append_vec_both_cap16,
    policy::BothByHeight<policy::VecPolicy, 16>,
    "append_only/vec+both_by_height<=16"
);
append_policy!(
    bench_append_vec_both_cap32,
    policy::BothByHeight<policy::VecPolicy, 32>,
    "append_only/vec+both_by_height<=32"
);
append_policy!(
    bench_append_raw_both_by_height,
    policy::BothByHeight<policy::RawPolicy>,
    "append_only/raw+both_by_height"
);
append_policy!(
    bench_append_raw_dedup_by_height,
    policy::DedupByHeight<policy::RawPolicy>,
    "append_only/raw+dedup_by_height"
);
append_policy!(
    bench_append_packed_by_height,
    policy::ByHeight<policy::PackedPolicy>,
    "append_only/packed+by_height"
);

/// Number of archetypes with and without splitting by height, and the stats of `subtree-stats`.
fn report_archetypes(files: &[JavaFile], trees: &[tree_sitter::Tree]) {
    use hyperast_gen_ts_java::append_only::{JavaTreeGen, SimpleStores};
    fn run<P: policy::Policy>(files: &[JavaFile], trees: &[tree_sitter::Tree]) {
        let mut stores = SimpleStores::<TStore, P>::default();
        let mut md_cache = Default::default();
        for (f, t) in files.iter().zip(trees) {
            let mut gen_ = JavaTreeGen::new(&mut stores, &mut md_cache);
            gen_.generate_file(f.name.as_bytes(), &f.text, t.walk());
        }
        let inner = &mut stores.node_store.inner;
        eprintln!(
            "{}: {} nodes in {} archetypes",
            std::any::type_name::<P>()
                .rsplit("::")
                .next()
                .unwrap_or(P::NAME),
            inner.len(),
            inner.archetype_count()
        );
        if P::HEIGHT_CAP != u32::MAX {
            let top: u32 = inner
                .archetypes_of_bucket(P::HEIGHT_CAP as usize)
                .iter()
                .map(|(_, l)| l)
                .sum();
            eprintln!(
                "  merged bucket (height >= {}): {} nodes, {:.1}% of the store, the rest is {} buckets processable in parallel",
                P::HEIGHT_CAP,
                top,
                100.0 * top as f64 / inner.len() as f64,
                P::HEIGHT_CAP,
            );
        }
        #[cfg(feature = "subtree-stats")]
        eprintln!("{}", inner.stats());
    }
    run::<policy::VecPolicy>(files, trees);
    run::<policy::ByHeight<policy::VecPolicy>>(files, trees);
    run::<policy::DedupByHeight<policy::VecPolicy>>(files, trees);
    run::<policy::BothByHeight<policy::VecPolicy, 8>>(files, trees);
    run::<policy::BothByHeight<policy::VecPolicy, 16>>(files, trees);
    run::<policy::BothByHeight<policy::VecPolicy, 32>>(files, trees);
}

fn java_files(c: &mut Criterion) {
    let (repo, rev) = open();
    let files = read_java_files(&repo, &rev);
    let bytes: u64 = files.iter().map(|f| f.text.len() as u64).sum();
    eprintln!("{} java files, {} bytes, at {}", files.len(), bytes, rev);

    let mut group = c.benchmark_group("Git");
    group.sample_size(10);
    group.throughput(Throughput::Bytes(bytes));
    group.bench_function("read", |b| {
        b.iter(|| black_box(read_java_files(&repo, &rev).len()))
    });
    group.finish();

    let language = hyperast_gen_ts_java::language();
    let trees: Vec<_> = files
        .iter()
        .map(|f| hyperast::tree_gen::utils_ts::tree_sitter_parse(&f.text, &language))
        .collect();
    if std::env::var_os("HYPERAST_BENCH_ONLY").is_none() {
        report_archetypes(&files, &trees);
    }
    let expected = bench_legion(c, &files, &trees, bytes, None);
    if selected("legion_ts_simp") {
        bench_legion_ts_simp(c, &files, &trees, bytes);
    }
    bench_bevy(c, &files, &trees, bytes, Some(expected));
    bench_hecs(c, &files, &trees, bytes, Some(expected));
    bench_boxed(c, &files, &trees, bytes, Some(expected));
    for f in [
        bench_append_vec,
        bench_append_raw,
        bench_append_packed,
        bench_append_plain,
        bench_append_interleaved,
        bench_append_vec_by_height,
        bench_append_raw_by_height,
        bench_append_packed_by_height,
        bench_append_vec_dedup_by_height,
        bench_append_vec_both_by_height,
        bench_append_raw_dedup_by_height,
        bench_append_raw_both_by_height,
        bench_append_vec_both_cap8,
        bench_append_vec_both_cap16,
        bench_append_vec_both_cap32,
    ] {
        f(c, &files, &trees, bytes, Some(expected));
    }
}

criterion_group!(benches, java_files);
criterion_main!(benches);

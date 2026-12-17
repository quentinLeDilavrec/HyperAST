//! Runs the construction of the java files of a repository in a backend, for profiling.
//!
//! `profile_backend <repo path> <rev> <legion|bevy|hecs|boxed> [iterations]`
use git2::{ObjectType, Repository, TreeWalkMode, TreeWalkResult};
use hyperast_gen_ts_java::TStore;

macro_rules! run {
    ($gen:ident, $stores:ty, $files:expr, $trees:expr, $iters:expr) => {{
        use hyperast_gen_ts_java::$gen::JavaTreeGen;
        for _ in 0..$iters {
            let mut stores = <$stores>::default();
            let mut md_cache = Default::default();
            let mut size = 0;
            for ((name, text), t) in $files.iter().zip(&$trees) {
                let mut g = JavaTreeGen::new(&mut stores, &mut md_cache);
                size += g
                    .generate_file(name.as_bytes(), text, t.walk())
                    .local
                    .metrics
                    .size;
            }
            eprintln!("size {size}");
        }
    }};
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let repo = Repository::open(&args[1]).unwrap();
    let commit = repo
        .revparse_single(&args[2])
        .unwrap()
        .peel_to_commit()
        .unwrap();
    let mut files: Vec<(String, Vec<u8>)> = vec![];
    commit
        .tree()
        .unwrap()
        .walk(TreeWalkMode::PreOrder, |_, e| {
            if e.kind() == Some(ObjectType::Blob) && e.name().is_some_and(|n| n.ends_with(".java"))
            {
                let b = repo.find_blob(e.id()).unwrap();
                files.push((e.name().unwrap().to_string(), b.content().to_vec()));
            }
            TreeWalkResult::Ok
        })
        .unwrap();
    let language = hyperast_gen_ts_java::language();
    let trees: Vec<_> = files
        .iter()
        .map(|(_, t)| hyperast::tree_gen::utils_ts::tree_sitter_parse(t, &language))
        .collect();
    let iters: usize = args.get(4).map_or(3, |s| s.parse().unwrap());
    match args[3].as_str() {
        "legion" => run!(
            legion_with_refs,
            hyperast::store::SimpleStores<TStore>,
            files,
            trees,
            iters
        ),
        "bevy" => run!(
            bevy,
            hyperast_gen_ts_java::bevy::SimpleStores<TStore>,
            files,
            trees,
            iters
        ),
        "hecs" => run!(
            hecs,
            hyperast_gen_ts_java::hecs::SimpleStores<TStore>,
            files,
            trees,
            iters
        ),
        "boxed" => run!(
            boxed,
            hyperast_gen_ts_java::boxed::SimpleStores<TStore>,
            files,
            trees,
            iters
        ),
        "append_vec" => {
            run!(append_only, hyperast_gen_ts_java::append_only::SimpleStores<TStore, hyperast::store::nodes::append_only::storage::VecPolicy>, files, trees, iters)
        }
        "append_raw" => {
            run!(append_only, hyperast_gen_ts_java::append_only::SimpleStores<TStore, hyperast::store::nodes::append_only::storage::RawPolicy>, files, trees, iters)
        }
        x => panic!("unknown backend {x}"),
    }
}

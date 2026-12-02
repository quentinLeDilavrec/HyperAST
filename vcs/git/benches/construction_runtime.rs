use criterion::measurement::Measurement;
use criterion::{BatchSize, BenchmarkGroup, BenchmarkId, Criterion, criterion_group};

use hyperast::types::HyperAST;
use hyperast_vcs_git::git::Forge;
use hyperast_vcs_git::multi_preprocessed::PreProcessedRepositories;
use hyperast_vcs_git::processing::RepoConfig;

// The heap statistics of jemalloc are used to measure the memory of the stores,
// see `memory`, it has to be the allocator of the whole benchmark.
#[cfg(not(target_env = "msvc"))]
#[global_allocator]
static GLOBAL: jemallocator::Jemalloc = jemallocator::Jemalloc;

struct Input {
    repo: hyperast_vcs_git::git::Repo,
    commit: &'static str,
    config: RepoConfig,
    fetch: bool,
}

fn inputs() -> Vec<Input> {
    vec![
        // Input {
        //     repo: hyperast_vcs_git::git::Forge::Github.repo("chromium", "chromium"),
        //     commit: "f461f9752e5918c5c87f2e3767bcb24945ee0fa0",
        //     config: hyperast_vcs_git::processing::RepoConfig::CppMake,
        //     fetch: false,
        // },
        Input {
            repo: Forge::Github.repo("INRIA", "spoon"),
            commit: "56e12a0c0e0e69ea70863011b4f4ca3305e0542b",
            config: RepoConfig::JavaMaven,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("INRIA", "spoon"),
            commit: "56e12a0c0e0e69ea70863011b4f4ca3305e0542b",
            config: RepoConfig::Java,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("INRIA", "spoon"),
            commit: "56e12a0c0e0e69ea70863011b4f4ca3305e0542b",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("pallets", "click"),
            commit: "8a1b1a33d739be05b7e91251e3c0dde77c5e152f",
            config: RepoConfig::Python,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("pallets", "click"),
            commit: "8a1b1a33d739be05b7e91251e3c0dde77c5e152f",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("pallets", "flask"),
            commit: "36e4a824f340fdee7ed50937ba8e7f6bc7d17f81",
            config: RepoConfig::Python,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("pallets", "flask"),
            commit: "36e4a824f340fdee7ed50937ba8e7f6bc7d17f81",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("malivinayak", "Multi-Programming"),
            commit: "5debb0d755d71f9714d2fcd3e11fdac66d055b4a",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("numpy", "numpy"),
            commit: "706b1035187baf72959059cd35ac1f5266e1932c",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("numpy", "numpy"),
            commit: "706b1035187baf72959059cd35ac1f5266e1932c",
            config: RepoConfig::Python,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("numpy", "numpy"),
            commit: "706b1035187baf72959059cd35ac1f5266e1932c",
            config: RepoConfig::Cpp,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("numpy", "numpy"),
            commit: "706b1035187baf72959059cd35ac1f5266e1932c",
            config: RepoConfig::C,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("microsoft", "vscode"),
            commit: "12717879c47434790e4e956f8e211dc6b1948efa",
            config: RepoConfig::Typescript,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("godotengine", "godot"),
            commit: "8222d0983aa49f0bd4d74dde05d1a801269231db",
            config: RepoConfig::Cpp,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("microsoft", "TypeScript"),
            commit: "8ef3e2f3d43c8c92bda9510c47f7d4d2b3aeca33",
            config: RepoConfig::Typescript,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("pola-rs", "polars"),
            commit: "5e9cf5c09d3c0c316cba1ced8282cb835f76df5f",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("pola-rs", "polars"),
            commit: "5e9cf5c09d3c0c316cba1ced8282cb835f76df5f",
            config: RepoConfig::Python,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("pola-rs", "polars"),
            commit: "5e9cf5c09d3c0c316cba1ced8282cb835f76df5f",
            config: RepoConfig::Rust,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("pandas-dev", "pandas"),
            commit: "d57b53693bb01efeba9e51281e6e676c226ba1ae",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("fastapi", "fastapi"),
            commit: "a497a025e7114ca442478ed28da7e0a1cdc6177a",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("scikit-learn", "scikit-learn"),
            commit: "aeadb51af96556dd0f884c0037c9dc9993449538",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("denoland", "deno"),
            commit: "dbcd1a9194f4a69b2ac96d925c90dcf9bf5a50cc",
            config: RepoConfig::Any,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("denoland", "deno"),
            commit: "dbcd1a9194f4a69b2ac96d925c90dcf9bf5a50cc",
            config: RepoConfig::Typescript,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("denoland", "deno"),
            commit: "dbcd1a9194f4a69b2ac96d925c90dcf9bf5a50cc",
            config: RepoConfig::Rust,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("tursodatabase", "turso"),
            commit: "f15d6c17aba5be052ea20893f7a52448ec63b370",
            config: RepoConfig::Rust,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("tursodatabase", "turso"),
            commit: "f15d6c17aba5be052ea20893f7a52448ec63b370",
            config: RepoConfig::Any, // Rust C Python Typescript Java
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("kraj", "musl"),
            commit: "8cb84492b0245d70b2cd0edd523e2b55c7ad67a9",
            config: RepoConfig::C,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("tursodatabase", "libsql"),
            commit: "ef758d96b9424a2d506f7e417f84b42b9b9a5412",
            config: RepoConfig::C,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("tursodatabase", "libsql"),
            commit: "ef758d96b9424a2d506f7e417f84b42b9b9a5412",
            config: RepoConfig::Rust,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("sqlite", "sqlite"),
            commit: "19688708136ddfac9ea459ce393d8f4391fb057b",
            config: RepoConfig::C,
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("sqlite", "sqlite"),
            commit: "19688708136ddfac9ea459ce393d8f4391fb057b",
            config: RepoConfig::Any, // C TCL Javascript Java
            fetch: true,
        },
        Input {
            repo: Forge::Github.repo("rust-lang", "rust"),
            commit: "f46ec5218fe7829ac18323b5ee0b409a63169f27",
            config: RepoConfig::Rust,
            fetch: true,
        },
    ]
}

fn construction_group(c: &mut Criterion) {
    let resummarize = c.is_resummarize();
    let Ok(throughput_kind) = c.get_throughput_kind().unwrap_or_default().parse();

    let mut group = c.benchmark_group("HyperAST Construction");

    let inputs = inputs();

    for (index, p) in inputs.iter().enumerate() {
        dbg!(p.repo.name(), p.config);
        let parameter = format!("{}_{:?}", p.repo.name(), p.config);
        let memory_id = format!("HyperAST Construction/HyperAST/{parameter}");
        if resummarize {
            thrpt(&throughput_kind, &mut group, p);
            group.only_resummarize(BenchmarkId::new("HyperAST", parameter));
            continue;
        }
        group.bench_with_input_prepared(
            BenchmarkId::new("HyperAST", parameter),
            &mut &p,
            |group, p| {
                if p.fetch {
                    p.repo
                        .fetch_with_cb(|s| {
                            eprintln!("{}", s);
                        })
                        .unwrap();
                };
                // Once per input, not part of the timed samples (and only if it is selected).
                memory::report(index, &memory_id);
                thrpt(&throughput_kind, group, p);
            },
            |b, (p, _)| {
                b.iter_batched(
                    || {
                        let mut repositories = PreProcessedRepositories::default();
                        repositories.register_config(p.repo.clone(), p.config);
                        let repo = repositories
                            .get_config(p.repo.clone())
                            .ok_or_else(|| "missing config for repository".to_string())
                            .unwrap();
                        (repositories, repo.nofetch())
                    },
                    |(mut repositories, repository)| {
                        let mut rw = single_commit(p.commit, &repository.repo).unwrap();
                        repositories.pre_process_chunk(&mut rw, &repository, usize::MAX)
                    },
                    BatchSize::PerIteration,
                )
            },
        );
    }
    group.finish()
}

fn single_commit<'repo>(
    commit: &str,
    repository: &'repo git2::Repository,
) -> Result<impl Iterator<Item = git2::Oid> + 'repo, git2::Error> {
    Ok(hyperast_vcs_git::git::Builder::new(repository)?
        .after(commit)?
        .first_parents()?
        .walk()?
        .take(1)
        .map(|x| x.expect("a valid commit oid")))
}

#[allow(dead_code)]
pub enum ThroughputKind {
    // proportional to snapshot sizes
    SnapshotSize,
    None,
}

impl std::fmt::Display for ThroughputKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ThroughputKind::SnapshotSize => write!(f, "SnapshotSize"),
            ThroughputKind::None => write!(f, "None"),
        }
    }
}

impl std::str::FromStr for ThroughputKind {
    type Err = std::convert::Infallible;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "SnapshotSize" => Ok(ThroughputKind::SnapshotSize),
            "None" => Ok(ThroughputKind::None),
            _ => Ok(ThroughputKind::SnapshotSize),
        }
    }
}

fn thrpt(
    throughput_kind: &ThroughputKind,
    group: &mut BenchmarkGroup<'_, impl Measurement>,
    p: &Input,
) {
    if let ThroughputKind::SnapshotSize = throughput_kind {
        let mut repositories = PreProcessedRepositories::default();
        repositories.register_config(p.repo.clone(), p.config);
        let repo = repositories
            .get_config(p.repo.clone())
            .ok_or_else(|| "missing config for repository".to_string())
            .unwrap();
        let r = repo.nofetch();
        let mut rw = single_commit(p.commit, &r.repo).unwrap();
        let c = repositories.pre_process_chunk(&mut rw, &r, usize::MAX);
        let id = repositories.get_commit(&r.config, &c[0]).unwrap().ast_root;
        let n = repositories.processor.main_stores.resolve(&id);
        use hyperast::types::WithStats;
        let throughput = n.size() as u64;
        group.throughput(criterion::Throughput::Elements(throughput));
    } else {
    }
}

// # Memory
//
// Time is sampled by criterion, memory is measured apart, once per input, in a fresh process:
// - the peak resident set size of a process never goes down, so it cannot be told apart from
//   what ran before in the same process (other inputs, the previous samples, ...),
// - the heap owned by the node store is measured by dropping it, which destroys the repositories.
//
// The benchmark re-executes itself, with `PROBE_ENV` set to the index of the input,
// that process constructs the commit once, and prints one line with what it measured.
//
// Set `HYPERAST_BENCH_MEMORY=0` to skip it, set `HYPERAST_BENCH_MEMORY_JSON` to a path to also
// append one json object per input to this file.
mod memory {
    use super::*;
    use std::io::Write;
    use std::process::{Command, Stdio};

    pub const PROBE_ENV: &str = "HYPERAST_CONSTRUCTION_PROBE";
    const SKIP_ENV: &str = "HYPERAST_BENCH_MEMORY";
    const JSON_ENV: &str = "HYPERAST_BENCH_MEMORY_JSON";
    const LINE_PREFIX: &str = "memory-probe";

    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub struct Report {
        /// Peak resident set size of the process before constructing anything (bytes),
        /// i.e., what the process costs by itself (binary, grammars, allocator, ...).
        pub max_rss_start: u64,
        /// Peak resident set size of the process (bytes), including `max_rss_start`.
        pub max_rss: u64,
        /// Heap allocated by the construction (bytes), the stores and everything else it keeps.
        /// It includes capacity that is never touched, so it can be more than the resident memory.
        pub heap: u64,
        /// Heap owned by the `NodeStoreInner` of the main stores (bytes).
        pub node_store: u64,
        /// Number of nodes in the node store.
        pub nodes: u64,
    }

    impl Report {
        fn to_line(self) -> String {
            format!(
                "{LINE_PREFIX} {} {} {} {} {}",
                self.max_rss_start, self.max_rss, self.heap, self.node_store, self.nodes
            )
        }

        fn from_line(line: &str) -> Option<Self> {
            let mut it = line.strip_prefix(LINE_PREFIX)?.split_whitespace();
            let mut next = || it.next()?.parse().ok();
            Some(Self {
                max_rss_start: next()?,
                max_rss: next()?,
                heap: next()?,
                node_store: next()?,
                nodes: next()?,
            })
        }
    }

    /// Peak resident set size of this process, in bytes.
    #[cfg(unix)]
    fn max_rss() -> u64 {
        // SAFETY: `rusage` is plain old data, `getrusage` only writes to it.
        let mut usage: libc::rusage = unsafe { std::mem::zeroed() };
        let r = unsafe { libc::getrusage(libc::RUSAGE_SELF, &mut usage) };
        assert_eq!(r, 0, "getrusage failed");
        let max_rss = usage.ru_maxrss as u64;
        // kilobytes on Linux, bytes on macOS
        if cfg!(target_os = "macos") {
            max_rss
        } else {
            max_rss * 1024
        }
    }

    #[cfg(not(unix))]
    fn max_rss() -> u64 {
        0
    }

    /// Bytes currently allocated on the heap, according to the global allocator (jemalloc).
    ///
    /// It counts capacity that is never touched, so it can be more than what is resident.
    #[cfg(not(target_env = "msvc"))]
    fn allocated() -> i64 {
        use jemalloc_ctl::{epoch, stats};
        // What this thread freed waits in its cache and counts as allocated until it is flushed.
        // SAFETY: `thread.tcache.flush` takes and returns nothing.
        let r = unsafe {
            jemalloc_sys::mallctl(
                c"thread.tcache.flush".as_ptr(),
                std::ptr::null_mut(),
                std::ptr::null_mut(),
                std::ptr::null_mut(),
                0,
            )
        };
        assert_eq!(r, 0, "cannot flush the thread cache of jemalloc");
        epoch::advance().unwrap();
        stats::allocated::read().unwrap() as i64
    }

    #[cfg(target_env = "msvc")]
    fn allocated() -> i64 {
        0
    }

    /// Constructs the commit of the input, then measures. Runs in the probe process.
    pub fn probe(index: usize) {
        let inputs = inputs();
        let p = &inputs[index];
        let max_rss_start = max_rss();
        let allocated_start = allocated();

        let mut repositories = PreProcessedRepositories::default();
        repositories.register_config(p.repo.clone(), p.config);
        let repo = repositories
            .get_config(p.repo.clone())
            .ok_or_else(|| "missing config for repository".to_string())
            .unwrap();
        let repository = repo.nofetch();
        let mut rw = single_commit(p.commit, &repository.repo).unwrap();
        repositories.pre_process_chunk(&mut rw, &repository, usize::MAX);

        let max_rss = max_rss();
        let heap = allocated() - allocated_start;

        // The heap owned by the node store is what gets freed when it is dropped.
        // The default one that takes its place only allocates what an empty one needs.
        let node_store = &mut repositories.processor.main_stores.node_store;
        let nodes = node_store.len() as u64;
        let inner = std::mem::take(&mut node_store.inner);
        let with = allocated();
        drop(inner);
        let node_store = (with - allocated()).max(0) as u64;

        let report = Report {
            max_rss_start,
            max_rss,
            heap: heap.max(0) as u64,
            node_store,
            nodes,
        };
        println!("{}", report.to_line());
    }

    /// Runs the probe in a new process, and returns what it measured.
    fn run_probe(index: usize) -> Result<Report, String> {
        let exe = std::env::current_exe().map_err(|e| e.to_string())?;
        let out = Command::new(exe)
            .env(PROBE_ENV, index.to_string())
            .stderr(Stdio::inherit())
            .output()
            .map_err(|e| e.to_string())?;
        if !out.status.success() {
            return Err(format!("the probe failed: {}", out.status));
        }
        String::from_utf8_lossy(&out.stdout)
            .lines()
            .find_map(Report::from_line)
            .ok_or_else(|| "the probe did not report anything".to_string())
    }

    fn mib(bytes: u64) -> f64 {
        bytes as f64 / (1024.0 * 1024.0)
    }

    /// Measures the input with the index, prints it, and appends it to the json file if asked.
    pub fn report(index: usize, id: &str) {
        if std::env::var(SKIP_ENV).is_ok_and(|v| v == "0") {
            return;
        }
        let r = match run_probe(index) {
            Ok(r) => r,
            Err(e) => {
                eprintln!("memory {id}: {e}");
                return;
            }
        };
        eprintln!(
            "memory {id}: max rss {:.1} MiB ({:.1} MiB for the bare process), heap {:.1} MiB, \
             node store {:.1} MiB ({} nodes, {:.0} bytes/node)",
            mib(r.max_rss),
            mib(r.max_rss_start),
            mib(r.heap),
            mib(r.node_store),
            r.nodes,
            r.node_store as f64 / r.nodes.max(1) as f64,
        );
        let Ok(path) = std::env::var(JSON_ENV) else {
            return;
        };
        let line = format!(
            "{{\"id\":{id:?},\"max_rss\":{},\"max_rss_start\":{},\"heap\":{},\"node_store\":{},\"nodes\":{}}}",
            r.max_rss, r.max_rss_start, r.heap, r.node_store, r.nodes
        );
        let file = std::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(&path);
        match file.and_then(|mut f| writeln!(f, "{line}")) {
            Ok(()) => {}
            Err(e) => eprintln!("cannot write the memory of {id} to {path}: {e}"),
        }
    }
}

criterion_group!(
    name = construction;
    config = Criterion::default().sample_size(10).measurement_time(std::time::Duration::from_secs(10)).configure_from_args();
    targets = construction_group
);

// Same as `criterion_main!(construction)`, but it also is the entry point of the probe processes.
fn main() {
    if let Some(index) = std::env::var(memory::PROBE_ENV)
        .ok()
        .and_then(|s| s.parse().ok())
    {
        memory::probe(index);
        return;
    }
    construction();
    Criterion::default().configure_from_args().final_summary();
}

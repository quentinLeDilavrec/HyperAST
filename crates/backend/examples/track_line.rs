//! Track the code on a given line of a file back in time, printing each change as it is found.
//!
//! ```text
//! cargo run --release -p backend --example track_line -- <commit> <file> <line> [max_commits]
//! ```
//!
//! For example, the PRNG seed in `Position::init` of Stockfish (the defaults):
//!
//! ```text
//! cargo run --release -p backend --example track_line -- \
//!     bfc7000597b8b5b0899e99bc911f6120a75c6297 src/position.cpp 115
//! ```
//!
//! The line is resolved to its code (without surrounding spaces) at the given commit,
//! then tracked through each commit pair with [`backend::track::track_aux`].
//! A line is printed whenever the code (or anything under it) changes.
//! Matches are all followed separately.

use std::collections::VecDeque;
use std::path::Path;
use std::sync::Arc;

use backend::AppState;
use backend::piece_of_code::{LocalPieceOfCode, PieceOfCode};
use backend::track::{
    Flags, MappingResult, Tracker, TrackingParam, TrackingQuery, get_commit_root, track_aux,
};

use hyperast::position::computing_path::child_at_offsets;
use hyperast::store::SimpleStores;
use hyperast::store::defaults::NodeIdentifier;
use hyperast_vcs_git::TStore;
use hyperast_vcs_git::git::{Forge, Oid, Repository};
use hyperast_vcs_git::processing::RepoConfig;

const USER: &str = "official-stockfish";
const NAME: &str = "Stockfish";
const DEFAULT_COMMIT: &str = "bfc7000597b8b5b0899e99bc911f6120a75c6297";
const DEFAULT_FILE: &str = "src/position.cpp";
const DEFAULT_LINE: usize = 115;
const DEFAULT_MAX_COMMITS: usize = 5000;
/// Number of commits pre-processed at once, smaller means results come sooner.
const CHUNK: usize = 16;

/// A tracked range in a file.
#[derive(Clone, Debug)]
struct At {
    file: String,
    start: usize,
    end: usize,
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let _ = tracing_subscriber::fmt()
        .with_env_filter(
            tracing_subscriber::EnvFilter::try_from_default_env().unwrap_or_else(|_| {
                "debug,hyperast_vcs_git=warn,blob=warn,backend::changes=warn".into()
            }),
        )
        .with_writer(std::io::stderr)
        .try_init();

    let mut args = std::env::args().skip(1);
    let start_rev = args.next().unwrap_or_else(|| DEFAULT_COMMIT.into());
    let file = args.next().unwrap_or_else(|| DEFAULT_FILE.into());
    let line: usize = args.next().map_or(Ok(DEFAULT_LINE), |x| x.parse())?;
    let max_commits: usize = args.next().map_or(Ok(DEFAULT_MAX_COMMITS), |x| x.parse())?;

    let state: Arc<AppState> = AppState::default().into();
    let spec = Forge::Github.repo(USER, NAME);
    let repo = (state.repositories.write().unwrap())
        .register_config(spec, RepoConfig::CppMake)
        .fetch();
    let git = &repo.repo;
    let start = git.revparse_single(&start_rev)?.peel_to_commit()?.id();

    let Some((s, e)) = locate_line(git, start, &file, line) else {
        return Err(format!("no code on line {line} of {file} at {start}").into());
    };
    // the code is read from the HyperAST, so the commit must be processed
    (state.repositories.write().unwrap())
        .pre_process_with_limit(&repo, "", &start.to_string(), 1)
        .map_err(|e| e.to_string())?;
    println!(
        "{} (start) {file}:{line}  {}",
        date(git, start),
        code_in_range(&state, &repo, start, &file, s, e).unwrap_or_default()
    );

    // what is currently tracked, one entry per match
    let mut active: VecDeque<At> = VecDeque::from([At {
        file: file.clone(),
        start: s,
        end: e,
    }]);

    // stop whenever the code or any of its descendant changes
    let mut flags = Flags::default();
    flags.upd = true;
    flags.child = true;

    let mut walked = 0;
    let mut head = start;
    while !active.is_empty() && walked < max_commits {
        let commits = (state.repositories.write().unwrap())
            .pre_process_with_limit(&repo, "", &head.to_string(), CHUNK)
            .map_err(|e| e.to_string())?;
        if commits.len() < 2 {
            println!("reached the first commit");
            break;
        }
        for pair in commits.windows(2) {
            let (src_oid, dst_oid) = (pair[0], pair[1]);
            walked += 1;
            // only what was queued for this pair, new entries are for the next one
            for _ in 0..active.len() {
                let cur = active.pop_front().unwrap();
                let query = TrackingQuery {
                    start: Some(cur.start),
                    end: Some(cur.end),
                    before: None,
                    flags: flags.clone(),
                };
                let param = TrackingParam {
                    user: USER.to_string(),
                    name: NAME.to_string(),
                    commit: src_oid,
                    file: cur.file.clone(),
                };
                let mut tracker = Tracker::new(&state, tokio::time::Instant::now(), query, param);
                match track_aux(&mut tracker, &repo, src_oid, dst_oid) {
                    Ok(MappingResult::Skipped { next, .. }) => {
                        // unchanged, continue from the matches
                        for m in next {
                            active.push_back(At {
                                file: m.file,
                                start: m.start,
                                end: m.end,
                            });
                        }
                    }
                    Ok(MappingResult::Direct { src, matches }) => {
                        if matches.is_empty() {
                            println!("{} no match before", short(src_oid));
                        }
                        for m in matches {
                            let (m, note) = refine(&state, &repo, src_oid, dst_oid, &src, m);
                            println!(
                                "{} {}  {}  (was {}){note}",
                                date(git, src_oid),
                                short(src_oid),
                                code_at(&state, &repo, src_oid, &src.path).unwrap_or_default(),
                                code_at(&state, &repo, m.commit, &m.path).unwrap_or_default(),
                            );
                            active.push_back(At {
                                file: m.file,
                                start: m.start,
                                end: m.end,
                            });
                        }
                    }
                    Ok(MappingResult::Missing { .. }) => {
                        println!("{} not found before", short(src_oid));
                    }
                    Ok(MappingResult::Error(e)) | Err(e) => {
                        println!("{} stopped: {e}", short(src_oid));
                    }
                }
            }
            if active.is_empty() || walked >= max_commits {
                break;
            }
        }
        // the last commit of the chunk is the first of the next one
        head = *commits.last().unwrap();
    }
    Ok(())
}

/// The texts of the number literals under `root`, found with a query on the HyperAST.
///
/// Short literals (less than 3 characters, like `0` or `1`) are ignored as they are too common
/// to identify a piece of code.
fn number_literals(stores: &SimpleStores<TStore>, root: NodeIdentifier) -> Vec<Literal> {
    use hyperast::position::position_accessors::WithPreOrderOffsets;
    use hyperast::position::{TreePath, compute_range, path_with_spaces};
    use hyperast::types::{LabelStore, Labeled};
    let query =
        hyperast_tsquery::Query::new("(number_literal) @x", hyperast_gen_ts_cpp::language())
            .unwrap();
    let cid = query.capture_index_for_name("x").unwrap();
    let pos = hyperast::position::StructuralPosition::new(root);
    let cursor = hyperast_tsquery::hyperast_cursor::TreeCursor::new(stores, pos);
    let mut r = vec![];
    for m in query.matches(cursor) {
        for n in m.nodes_for_capture_index(cid) {
            let Some(id) = n.pos.node() else {
                continue;
            };
            let node = stores.node_store.resolve(*id);
            let Some(l) = node.try_get_label() else {
                continue;
            };
            let text = stores.label_store.resolve(l);
            if text.len() < 3 {
                continue;
            }
            // byte range of the capture relative to `root`
            let offsets: Vec<u16> = n.pos.iter_offsets().collect();
            let with_spaces = child_at_offsets(stores, root, offsets.iter().copied()) == Some(*id);
            let offsets = if with_spaces {
                offsets
            } else {
                path_with_spaces(root, &mut offsets.iter().copied(), stores).0
            };
            let (start, end, found) = compute_range(root, &mut offsets.into_iter(), stores);
            debug_assert_eq!(found, *id);
            r.push(Literal {
                id: *id,
                start,
                end,
            });
        }
    }
    r
}

/// A number literal in a tree, with its byte range relative to the root of the tree.
///
/// Identical literals share the same identifier, as nodes are deduplicated.
struct Literal {
    id: NodeIdentifier,
    start: usize,
    end: usize,
}

/// The code of a node, serialized from the HyperAST, with whitespace collapsed.
fn code(stores: &SimpleStores<TStore>, node: NodeIdentifier) -> String {
    let s = hyperast::nodes::TextSerializer::new(stores, node).to_string();
    s.split_whitespace().collect::<Vec<_>>().join(" ")
}

/// The code at `path` (offsets from the root) in a commit.
fn code_at(
    state: &Arc<AppState>,
    repo: &hyperast_vcs_git::processing::ConfiguredRepo2,
    oid: Oid,
    path: &[u16],
) -> Option<String> {
    let repositories = state.repositories.read().unwrap();
    let stores = &repositories.processor.main_stores;
    let root = get_commit_root(&repositories, &repo.config, oid).ok()?;
    let node = child_at_offsets(stores, root, path.iter().copied())?;
    Some(code(stores, node))
}

/// The code of the smallest node covering a byte range of a file in a commit.
fn code_in_range(
    state: &Arc<AppState>,
    repo: &hyperast_vcs_git::processing::ConfiguredRepo2,
    oid: Oid,
    file: &str,
    start: usize,
    end: usize,
) -> Option<String> {
    let repositories = state.repositories.read().unwrap();
    let stores = &repositories.processor.main_stores;
    let root = get_commit_root(&repositories, &repo.config, oid).ok()?;
    let (file_node, _) =
        hyperast_vcs_git::preprocessed::child_at_path_tracked(stores, root, file.split("/"))?;
    let (node, _) = hyperast::position::resolve_range(file_node, start, Some(end), stores);
    Some(code(stores, node))
}

/// Structural mapping can match code that merely looks alike (e.g., two declarations of `s`),
/// and miss the code that actually carries the value, which was moved.
///
/// When a match lost all the numeric literals of the tracked code,
/// track the literals themselves and, if one is found elsewhere,
/// follow its enclosing statement instead.
fn refine(
    state: &Arc<AppState>,
    repo: &hyperast_vcs_git::processing::ConfiguredRepo2,
    src_oid: Oid,
    dst_oid: Oid,
    src: &LocalPieceOfCode<NodeIdentifier, u16>,
    m: PieceOfCode<NodeIdentifier, u16>,
) -> (PieceOfCode<NodeIdentifier, u16>, String) {
    // the literals of the tracked code, and of what it was matched with
    let (lits, new_lits) = {
        let repositories = state.repositories.read().unwrap();
        let stores = &repositories.processor.main_stores;
        let node_at = |oid, path: &[u16]| {
            let root = get_commit_root(&repositories, &repo.config, oid).ok()?;
            child_at_offsets(stores, root, path.iter().copied())
        };
        let (Some(old_node), Some(new_node)) =
            (node_at(src_oid, &src.path), node_at(m.commit, &m.path))
        else {
            return (m, String::new());
        };
        (
            number_literals(stores, old_node),
            number_literals(stores, new_node),
        )
    };
    if lits.is_empty() || lits.iter().any(|l| new_lits.iter().any(|n| n.id == l.id)) {
        return (m, String::new());
    }
    // every number literal of the tracked code is tracked, at its exact position
    for Literal { id, start, end } in lits {
        let lit = {
            let repositories = state.repositories.read().unwrap();
            code(&repositories.processor.main_stores, id)
        };
        let query = TrackingQuery {
            start: Some(src.start + start),
            end: Some(src.start + end),
            before: None,
            flags: Flags::default(),
        };
        let param = TrackingParam {
            user: USER.to_string(),
            name: NAME.to_string(),
            commit: src_oid,
            file: src.file.clone(),
        };
        let mut tracker = Tracker::new(state, tokio::time::Instant::now(), query, param);
        let found = match track_aux(&mut tracker, repo, src_oid, dst_oid) {
            Ok(MappingResult::Direct { matches, .. }) => matches,
            Ok(MappingResult::Skipped { next, .. }) => next,
            _ => continue,
        };
        for l in found {
            let repositories = state.repositories.read().unwrap();
            let Ok(root) = get_commit_root(&repositories, &repo.config, dst_oid) else {
                continue;
            };
            let stores = &repositories.processor.main_stores;
            // the literal itself must have been found, i.e., the very same node
            let found = child_at_offsets(stores, root, l.path.iter().copied());
            if found != Some(id) {
                continue;
            }
            // widen to the enclosing statement
            for k in 1..=4.min(l.path.len()) {
                let path = &l.path[..l.path.len() - k];
                let local = LocalPieceOfCode::<_, u16>::from_root_and_offsets(stores, root, path);
                let Some(node) = child_at_offsets(stores, root, path.iter().copied()) else {
                    break;
                };
                let text = code(stores, node);
                if text.len() > 200 {
                    break;
                }
                if text.trim_end().ends_with(';') {
                    let widened = PieceOfCode {
                        user: USER.to_string(),
                        name: NAME.to_string(),
                        commit: dst_oid,
                        path: local.path,
                        path_ids: local.path_ids,
                        file: local.file,
                        start: local.start,
                        end: local.end,
                    };
                    return (widened, format!("  [followed the literal {lit}]"));
                }
            }
            return (l, format!("  [followed the literal {lit}]"));
        }
    }
    (m, String::new())
}

/// The code on a line (1-based), without the surrounding spaces.
fn locate_line(git: &Repository, commit: Oid, file: &str, line: usize) -> Option<(usize, usize)> {
    let content = blob(git, commit, file)?;
    let content = std::str::from_utf8(&content).ok()?;
    let mut offset = 0;
    for (i, l) in content.split_inclusive('\n').enumerate() {
        if i + 1 == line {
            let start = offset + (l.len() - l.trim_start().len());
            let end = offset + l.trim_end().len();
            return (start < end).then_some((start, end));
        }
        offset += l.len();
    }
    None
}

fn blob(git: &Repository, commit: Oid, file: &str) -> Option<Vec<u8>> {
    let tree = git.find_commit(commit).ok()?.tree().ok()?;
    let entry = tree.get_path(Path::new(file)).ok()?;
    let blob = entry.to_object(git).ok()?.peel_to_blob().ok()?;
    Some(blob.content().to_vec())
}

fn short(oid: Oid) -> String {
    oid.to_string()[..10].to_string()
}

fn date(git: &Repository, oid: Oid) -> String {
    let secs = git.find_commit(oid).map_or(0, |c| c.time().seconds());
    let days = secs.div_euclid(86_400);
    // civil from days, see http://howardhinnant.github.io/date_algorithms.html
    let z = days + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z.rem_euclid(146_097);
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let d = doy - (153 * mp + 2) / 5 + 1;
    let m = if mp < 10 { mp + 3 } else { mp - 9 };
    let y = yoe + era * 400 + i64::from(m <= 2);
    format!("{y:04}-{m:02}-{d:02}")
}

//! Track the evolution of Stockfish's chess piece values through its history.
//!
//! Inspired by <https://blog.mathieuacher.com/ChessPiecesValues/>.
//!
//! We locate the value declaration of each piece (e.g., `PawnValue = 208`) in
//! `src/types.h` at a recent commit, then walk the history backward, commit
//! pair by pair, with [`backend::track::track_pair`]. All pieces are tracked
//! together and a line is printed as soon as the value of a piece changes.
//! The tracking follows the declarations even if they are moved or renamed
//! (e.g., `PawnValueMg` -> `PawnValue`), so the names are only used to find the
//! starting point.
//!
//! It clones Stockfish (network access needed) the first time, and is slow, so
//! prefer running it in release mode:
//!
//! ```text
//! cargo run --release -p backend --example track_piece_values
//! cargo run --release -p backend --example track_piece_values -- <commit> <file> <max_commits>
//! ```
//!
//! Set `RUST_LOG=backend=warn` for more details.

use std::collections::VecDeque;
use std::path::Path;
use std::sync::Arc;

use backend::AppState;
use backend::piece_of_code::{LocalPieceOfCode, PieceOfCode};
use backend::track::{
    Flags, MappingResult, Tracker, TrackingParam, TrackingQuery, get_commit_root, track_aux,
};
use hyperast::store::SimpleStores;
use hyperast::store::defaults::NodeIdentifier;
use hyperast_vcs_git::TStore;
use hyperast_vcs_git::git::{Forge, Oid, Repository};
use hyperast_vcs_git::processing::RepoConfig;

const USER: &str = "official-stockfish";
const NAME: &str = "Stockfish";
/// Default commit to start from, see also `benchmark_diffs/src/repo_dataset.rs`.
const DEFAULT_COMMIT: &str = "f3bfce353168b03e4fedce515de1898c691f81ec";
const DEFAULT_FILE: &str = "src/types.h";
/// Maximum number of commits walked back.
const DEFAULT_MAX_COMMITS: usize = 5000;
/// Number of commits pre-processed at once, smaller means results come sooner.
const CHUNK: usize = 16;

/// Names used at the starting commit to find the declarations.
const PIECES: [&str; 5] = [
    "PawnValue",
    "KnightValue",
    "BishopValue",
    "RookValue",
    "QueenValue",
];

type Res = MappingResult<NodeIdentifier, u16>;

/// The result of the last step on a piece, i.e., a piece being tracked back in time.
///
/// The match of the last step gives the next thing to track.
fn seed(commit: Oid, file: &str, start: usize, end: usize) -> Res {
    let local = LocalPieceOfCode {
        file: file.to_string(),
        start,
        end,
        path: vec![],
        path_ids: vec![],
    };
    let next = PieceOfCode {
        user: USER.to_string(),
        name: NAME.to_string(),
        commit,
        path: vec![],
        file: file.to_string(),
        start,
        end,
        path_ids: vec![],
    };
    MappingResult::Skipped {
        nodes: 0,
        src: local,
        next: vec![next],
    }
}

/// What to track next, according to the last result.
fn next_of(res: &Res) -> Option<&PieceOfCode<NodeIdentifier, u16>> {
    match res {
        MappingResult::Skipped { next, .. } => next.first(),
        MappingResult::Direct { matches, .. } => matches.first(),
        _ => None,
    }
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let _ = tracing_subscriber::fmt()
        .with_env_filter(
            tracing_subscriber::EnvFilter::try_from_default_env().unwrap_or_else(|_| {
                "info,hyperast_vcs_git=warn,blob=warn,backend::changes=warn".into()
            }),
        )
        .with_writer(std::io::stderr)
        .try_init();

    let mut args = std::env::args().skip(1);
    let start_rev = args.next().unwrap_or_else(|| DEFAULT_COMMIT.into());
    let file = args.next().unwrap_or_else(|| DEFAULT_FILE.into());
    let max_commits: usize = match args.next() {
        Some(x) => x.parse()?,
        None => DEFAULT_MAX_COMMITS,
    };

    let state: Arc<AppState> = AppState::default().into();
    let spec = Forge::Github.repo(USER, NAME);
    let repo = (state.repositories.write().unwrap())
        .register_config(spec, RepoConfig::CppMake)
        .fetch();
    let git = &repo.repo;
    // any revision, e.g., a short hash
    let start = git.revparse_single(&start_rev)?.peel_to_commit()?.id();
    // the code is read from the HyperAST, so the commit must be processed
    (state.repositories.write().unwrap())
        .pre_process_with_limit(&repo, "", &start.to_string(), 1)
        .map_err(|e| e.to_string())?;

    let mut active: VecDeque<(&'static str, Res)> = VecDeque::new();
    for piece in PIECES {
        let Some((start_pos, end_pos)) = locate_declaration(git, start, &file, piece) else {
            eprintln!("could not find the declaration of `{piece}` in {file} at {start}");
            continue;
        };
        println!(
            "{:<11} {} (start)       {}",
            piece,
            date(git, start),
            code_in_range(&state, &repo, start, &file, start_pos, end_pos).unwrap_or_default()
        );
        active.push_back((piece, seed(start, &file, start_pos, end_pos)));
    }

    // stop whenever the declaration or any of its descendant changes,
    // i.e., when the value is modified.
    let mut flags = Flags::default();
    flags.upd = true;
    flags.child = true;
    // flags.parent = true;

    let mut walked = 0;
    let mut head = start;
    while !active.is_empty() && walked < max_commits {
        log::warn!("{} active at {head}", active.len());
        // pre-process a few commits at a time to stream the results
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
            // only process what was queued for this pair, new entries are for the next one
            for _ in 0..active.len() {
                let (piece, last) = active.pop_front().unwrap();
                let Some(prev) = next_of(&last) else {
                    continue;
                };

                if prev.start == 0 {
                    log::warn!(
                        "we had low precision on {} {}:{}..{}",
                        short(src_oid),
                        prev.file,
                        prev.start,
                        prev.end
                    );
                    panic!();
                }
                let query = TrackingQuery {
                    start: Some(prev.start),
                    end: Some(prev.end),
                    before: None,
                    flags: flags.clone(),
                };
                let param = TrackingParam {
                    user: USER.to_string(),
                    name: NAME.to_string(),
                    commit: src_oid,
                    file: prev.file.clone(),
                };
                let mut tracker = Tracker::new(&state, tokio::time::Instant::now(), query, param);

                let res: Res = match track_aux(&mut tracker, &repo, src_oid, dst_oid) {
                    Ok(r) => r,
                    Err(e) => MappingResult::Error(e),
                };
                // each match is tracked separately from now on
                match res {
                    MappingResult::Skipped { nodes, src, next } => {
                        // unchanged, continue from the matches
                        for m in next {
                            check_growth(piece, src_oid, prev, &m);
                            let src = src.clone();
                            if m.start == 0 {
                                log::warn!(
                                    "we lost precision on {} {}:{}..{}",
                                    short(src_oid),
                                    src.file,
                                    src.start,
                                    src.end
                                );
                                panic!();
                            }
                            if m.end - m.start > 1000 {
                                log::warn!(
                                    "we lost some precision on {} {}:{}..{}",
                                    short(src_oid),
                                    src.file,
                                    src.start,
                                    src.end
                                );
                                panic!();
                            }
                            let next = vec![m];
                            active.push_back((piece, MappingResult::Skipped { nodes, src, next }));
                        }
                    }
                    MappingResult::Direct { src, matches } => {
                        log::warn!("direct {}", matches.len());
                        if matches.is_empty() {
                            println!("==> {piece:<11} no match before {}", short(src_oid));
                        }
                        // `src` is the version in `src_oid`, `m` the one in its parent
                        for m in matches {
                            check_growth(piece, src_oid, prev, &m);
                            if m.start == 0 {
                                log::warn!(
                                    "we lost precision on {} {}:{}..{}",
                                    short(m.commit),
                                    m.file,
                                    m.start,
                                    m.end
                                );
                                continue;
                            }
                            let long_text =
                                code_at(&state, &repo, src_oid, &src.path).unwrap_or_default();
                            let was_text =
                                code_at(&state, &repo, m.commit, &m.path).unwrap_or_default();
                            println!(
                                "===> {piece:<11} {} {}  {long_text}  (was {was_text})",
                                date(git, src_oid),
                                short(src_oid),
                            );
                            if was_text.len() > 1000 {
                                eprintln!("{}:{}..{}", m.file, m.start, m.end);
                                panic!();
                            }
                            if long_text.len() > 1000 {
                                eprintln!("{}:{}..{}", src.file, src.start, src.end);
                                panic!();
                            }
                            let src = src.clone();
                            let matches = vec![m];
                            active.push_back((piece, MappingResult::Direct { src, matches }));
                        }
                    }
                    MappingResult::Missing { src, .. } => {
                        // e.g., an enumerator refactored into a variable declaration,
                        // the declaration cannot be mapped but its parts can
                        let Some((what, m)) = fallback_track(&state, &repo, src_oid, dst_oid, &src)
                        else {
                            println!("{piece:<11} not found before {}", short(src_oid));
                            continue;
                        };
                        check_growth(piece, src_oid, prev, &m);
                        println!(
                            "===> {piece:<11} {} {}  {}  (was {}, found through its {what})",
                            date(git, src_oid),
                            short(src_oid),
                            code_at(&state, &repo, src_oid, &src.path).unwrap_or_default(),
                            code_at(&state, &repo, m.commit, &m.path).unwrap_or_default(),
                        );
                        let matches = vec![m];
                        active.push_back((piece, MappingResult::Direct { src, matches }));
                    }
                    MappingResult::Error(e) => {
                        println!("{piece:<11} stopped: {e}");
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

/// Find the line declaring `name` (e.g. `PawnValue = 208,`) in `file` at `commit`.
fn locate_declaration(
    git: &Repository,
    commit: Oid,
    file: &str,
    name: &str,
) -> Option<(usize, usize)> {
    let content = blob(git, commit, file)?;
    let content = std::str::from_utf8(&content).ok()?;
    let mut offset = 0;
    for line in content.split_inclusive('\n') {
        let trimmed = line.trim();
        if let Some(i) = trimmed.find(name).filter(|_| !trimmed.starts_with("//")) {
            // the declaration alone, a line can hold several (e.g., `PawnValueMg = 188, PawnValueEg = 248,`)
            let from = offset + (line.len() - line.trim_start().len()) + i;
            let rest = &content[from..offset + line.trim_end().len()];
            let ident_len = rest
                .find(|c: char| !(c.is_alphanumeric() || c == '_'))
                .unwrap_or(rest.len());
            let after = rest[ident_len..].trim_start();
            if let Some(value) = after.strip_prefix('=') {
                let value = value.trim_start();
                let value_len = value
                    .find(|c: char| !(c.is_alphanumeric() || c == '_'))
                    .unwrap_or(value.len());
                let end = from + (rest.len() - value.len()) + value_len;
                return Some((from, end));
            }
        }
        offset += line.len();
    }
    None
}

fn blob(git: &Repository, commit: Oid, file: &str) -> Option<Vec<u8>> {
    let tree = git.find_commit(commit).ok()?.tree().ok()?;
    let entry = tree.get_path(Path::new(file)).ok()?;
    let blob = entry.to_object(git).ok()?.peel_to_blob().ok()?;
    Some(blob.content().to_vec())
}

/// Whether a node has an `=` token among its direct children,
/// e.g., an enumerator (`A = 1`) or an init declarator (`a = 1`).
fn has_assignment_token(stores: &SimpleStores<TStore>, node: NodeIdentifier) -> bool {
    use hyperast::types::{HyperAST, HyperType, WithChildren};
    let n = stores.resolve(&node);
    let Some(cs) = n.children() else {
        return false;
    };
    cs.enumerate()
        .any(|(_, c)| stores.resolve_type(&c).as_static_str() == "=")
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
    let node =
        hyperast::position::computing_path::child_at_offsets(stores, root, path.iter().copied())?;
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

/// The nodes captured by `@x` in `query` under `root`, in pre-order,
/// with their byte range relative to `root`.
fn captures(
    stores: &SimpleStores<TStore>,
    root: NodeIdentifier,
    query: &str,
) -> Vec<(NodeIdentifier, usize, usize)> {
    use hyperast::position::position_accessors::WithPreOrderOffsets;
    use hyperast::position::{TreePath, compute_range, path_with_spaces};
    let query = hyperast_tsquery::Query::new(query, hyperast_gen_ts_cpp::language()).unwrap();
    let cid = query.capture_index_for_name("x").unwrap();
    let pos = hyperast::position::StructuralPosition::new(root);
    let cursor = hyperast_tsquery::hyperast_cursor::TreeCursor::new(stores, pos);
    let mut r = vec![];
    for m in query.matches(cursor) {
        for n in m.nodes_for_capture_index(cid) {
            let Some(id) = n.pos.node() else {
                continue;
            };
            let offsets: Vec<u16> = n.pos.iter_offsets().collect();
            // offsets may or may not count the spaces
            let with_spaces = hyperast::position::computing_path::child_at_offsets(
                stores,
                root,
                offsets.iter().copied(),
            ) == Some(*id);
            let offsets = if with_spaces {
                offsets
            } else {
                path_with_spaces(root, &mut offsets.iter().copied(), stores).0
            };
            let (start, end, found) = compute_range(root, &mut offsets.into_iter(), stores);
            debug_assert_eq!(found, *id);
            r.push((*id, start, end));
        }
    }
    r
}

/// Fallback when a declaration (`.. name = value ..`) cannot be mapped:
/// track its parts, first its identifier then its literal, and widen the match
/// to the smallest ancestor that is itself an assignment (contains a `=`).
///
/// Returns what was tracked and the match.
fn fallback_track(
    state: &Arc<AppState>,
    repo: &hyperast_vcs_git::processing::ConfiguredRepo2,
    src_oid: Oid,
    dst_oid: Oid,
    src: &LocalPieceOfCode<NodeIdentifier, u16>,
) -> Option<(&'static str, PieceOfCode<NodeIdentifier, u16>)> {
    // the parts of the declaration, found with queries on the HyperAST (first of each kind)
    let candidates: Vec<(&'static str, usize, usize)> = {
        let repositories = state.repositories.read().unwrap();
        let stores = &repositories.processor.main_stores;
        let root = get_commit_root(&repositories, &repo.config, src_oid).ok()?;
        let node = hyperast::position::computing_path::child_at_offsets(
            stores,
            root,
            src.path.iter().copied(),
        )?;
        [
            ("identifier", "(identifier) @x"),
            ("literal", "(number_literal) @x"),
        ]
        .into_iter()
        .filter_map(|(what, query)| {
            let (_, start, end) = captures(stores, node, query).into_iter().next()?;
            Some((what, start, end))
        })
        .collect()
    };
    for (what, start, end) in candidates {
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
        let matches = match track_aux(&mut tracker, repo, src_oid, dst_oid) {
            Ok(MappingResult::Direct { matches, .. }) => matches,
            Ok(MappingResult::Skipped { next, .. }) => next,
            _ => continue,
        };
        let Some(m) = matches.into_iter().next() else {
            continue;
        };
        // widen to the enclosing assignment
        let repositories = state.repositories.read().unwrap();
        let root = get_commit_root(&repositories, &repo.config, dst_oid).ok()?;
        let stores = &repositories.processor.main_stores;
        for k in 1..=3.min(m.path.len()) {
            let path = &m.path[..m.path.len() - k];
            let local = LocalPieceOfCode::<_, u16>::from_root_and_offsets(stores, root, path);
            let Some(node) = hyperast::position::computing_path::child_at_offsets(
                stores,
                root,
                path.iter().copied(),
            ) else {
                break;
            };
            // the size comes from the HyperAST (byte length of the node)
            if local.end - local.start > 400 {
                break;
            }
            if has_assignment_token(stores, node) {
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
                return Some((what, widened));
            }
        }
        return Some((what, m));
    }
    None
}

/// A match much larger than what was tracked is a sign of lost precision,
/// e.g., the match is an ancestor of what we want, or of a range resolved to a wrong node.
fn check_growth(
    piece: &str,
    src_oid: Oid,
    prev: &PieceOfCode<NodeIdentifier, u16>,
    m: &PieceOfCode<NodeIdentifier, u16>,
) {
    let before = prev.end - prev.start;
    let after = m.end - m.start;
    if after > 4 * before + 64 {
        println!(
            "!!! {piece:<11} {} range grew from {before} to {after} bytes: {}:{}..{} -> {}:{}..{}",
            short(src_oid),
            prev.file,
            prev.start,
            prev.end,
            m.file,
            m.start,
            m.end,
        );
    }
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

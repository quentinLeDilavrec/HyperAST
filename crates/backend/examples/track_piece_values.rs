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
use backend::track::{Flags, MappingResult, Tracker, TrackingParam, TrackingQuery, track_aux};
use hyperast::store::defaults::NodeIdentifier;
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
const PIECES: [&str; 1] = [
    "PawnValue",
    // "KnightValue",
    // "BishopValue",
    // "RookValue",
    // "QueenValue",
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
            tracing_subscriber::EnvFilter::try_from_default_env()
                .unwrap_or_else(|_| "debug".into()),
        )
        .try_init();

    let mut args = std::env::args().skip(1);
    let start: Oid = args
        .next()
        .unwrap_or_else(|| DEFAULT_COMMIT.into())
        .parse()?;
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
            text_of(git, start, &file, start_pos, end_pos).unwrap_or_default()
        );
        active.push_back((piece, seed(start, &file, start_pos, end_pos)));
    }

    // stop whenever the declaration or any of its descendant changes,
    // i.e., when the value is modified.
    let mut flags = Flags::default();
    flags.upd = true;
    flags.child = true;
    flags.parent = true;

    let mut walked = 0;
    let mut head = start;
    while !active.is_empty() && walked < max_commits {
        log::warn!("active: {}", active.len());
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
                            let long_text = text_of(git, src_oid, &src.file, src.start, src.end)
                                .unwrap_or_default();
                            let was_text =
                                text_of(git, m.commit, &m.file, m.start, m.end).unwrap_or_default();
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
                    MappingResult::Missing { .. } => {
                        println!("{piece:<11} not found before {}", short(src_oid));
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
        if trimmed.contains(name) && trimmed.contains('=') && !trimmed.starts_with("//") {
            let start = offset + (line.len() - line.trim_start().len());
            let end = offset + line.trim_end().len();
            return Some((start, end));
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

/// The source text of a byte range, with whitespace collapsed.
fn text_of(git: &Repository, commit: Oid, file: &str, start: usize, end: usize) -> Option<String> {
    let content = blob(git, commit, file)?;
    let bytes = content.get(start..end)?;
    let s = String::from_utf8_lossy(bytes);
    Some(s.split_whitespace().collect::<Vec<_>>().join(" "))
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

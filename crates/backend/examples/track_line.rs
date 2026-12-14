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
use hyperast::store::defaults::NodeIdentifier;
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
    println!(
        "{} (start) {file}:{line}  {}",
        date(git, start),
        text_of(git, start, &file, s, e).unwrap_or_default()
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
                                text_of(git, src_oid, &src.file, src.start, src.end)
                                    .unwrap_or_default(),
                                text_of(git, m.commit, &m.file, m.start, m.end).unwrap_or_default(),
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

/// Numeric literals of a text (at least 3 characters, to ignore noise like `0` or `1`),
/// with their offsets.
fn literals(s: &str) -> Vec<(usize, &str)> {
    let mut r = vec![];
    let mut i = 0;
    for tok in s.split(|c: char| !(c.is_alphanumeric() || c == '_')) {
        if tok.len() >= 3 && tok.starts_with(|c: char| c.is_ascii_digit()) {
            r.push((s[i..].find(tok).unwrap() + i, tok));
        }
        i = s[i..].find(tok).map_or(i, |p| i + p + tok.len());
    }
    r
}

fn raw_text(git: &Repository, commit: Oid, file: &str, start: usize, end: usize) -> Option<String> {
    let content = blob(git, commit, file)?;
    let bytes = content.get(start..end)?;
    Some(String::from_utf8_lossy(bytes).into_owned())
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
    let git = &repo.repo;
    let Some(old) = raw_text(git, src_oid, &src.file, src.start, src.end) else {
        return (m, String::new());
    };
    let lits = literals(&old);
    let new = raw_text(git, m.commit, &m.file, m.start, m.end).unwrap_or_default();
    if lits.is_empty() || lits.iter().any(|(_, l)| new.contains(l)) {
        return (m, String::new());
    }
    for (off, lit) in lits {
        let query = TrackingQuery {
            start: Some(src.start + off),
            end: Some(src.start + off + lit.len()),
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
            // the literal itself must have been found
            if raw_text(git, l.commit, &l.file, l.start, l.end).as_deref() != Some(lit) {
                continue;
            }
            // widen to the enclosing statement
            let repositories = state.repositories.read().unwrap();
            let Ok(root) = get_commit_root(&repositories, &repo.config, dst_oid) else {
                continue;
            };
            let stores = &repositories.processor.main_stores;
            for k in 1..=4.min(l.path.len()) {
                let path = &l.path[..l.path.len() - k];
                let local = LocalPieceOfCode::<_, u16>::from_root_and_offsets(stores, root, path);
                let Some(text) = raw_text(git, dst_oid, &local.file, local.start, local.end) else {
                    break;
                };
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

/// The source text of a byte range, with whitespace collapsed.
fn text_of(git: &Repository, commit: Oid, file: &str, start: usize, end: usize) -> Option<String> {
    let content = blob(git, commit, file)?;
    let bytes = content.get(start..end)?;
    let s = String::from_utf8_lossy(bytes);
    Some(s.split_whitespace().collect::<Vec<_>>().join(" "))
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

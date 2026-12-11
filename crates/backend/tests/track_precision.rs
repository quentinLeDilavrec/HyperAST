//! Tracking a small piece of code between two commits must not give back a much larger one.

use std::sync::Arc;

use backend::AppState;
use backend::track::{Flags, MappingResult, Tracker, TrackingParam, TrackingQuery, track_aux};
use hyperast_vcs_git::git::Forge;
use hyperast_vcs_git::processing::RepoConfig;

const COMMIT: &str = "f3bfce353168b03e4fedce515de1898c691f81ec";
const FILE: &str = "src/types.h";

fn flags() -> Flags {
    let mut flags = Flags::default();
    flags.upd = true;
    flags.child = true;
    flags.parent = true;
    flags
}

#[ignore] // needs a local clone of Stockfish, and is slow
#[test]
fn track_pawn_value_one_step() {
    let _ = tracing_subscriber::fmt()
        .with_env_filter("backend=debug")
        .try_init();
    let state: Arc<AppState> = AppState::default().into();
    let repo = (state.repositories.write().unwrap())
        .register_config(
            Forge::Github.repo("official-stockfish", "Stockfish"),
            RepoConfig::CppMake,
        )
        .fetch();
    let commits = (state.repositories.write().unwrap())
        .pre_process_with_limit(&repo, "", COMMIT, 2)
        .unwrap();
    let (src_oid, dst_oid) = (commits[0], commits[1]);

    let blob = {
        let tree = repo.repo.find_commit(src_oid).unwrap().tree().unwrap();
        let entry = tree.get_path(std::path::Path::new(FILE)).unwrap();
        let blob = entry.to_object(&repo.repo).unwrap().peel_to_blob().unwrap();
        String::from_utf8(blob.content().to_vec()).unwrap()
    };
    let line = (blob.lines())
        .find(|l| l.contains("PawnValue") && l.contains('=') && !l.trim().starts_with("//"))
        .unwrap();
    let start = line.as_ptr() as usize - blob.as_ptr() as usize;
    let end = start + line.trim_end().len();

    let query = TrackingQuery {
        start: Some(start),
        end: Some(end),
        before: None,
        flags: flags(),
    };
    let param = TrackingParam {
        user: "official-stockfish".to_string(),
        name: "Stockfish".to_string(),
        commit: src_oid,
        file: FILE.to_string(),
    };
    let mut tracker = Tracker::new(&state, tokio::time::Instant::now(), query, param);
    let res = track_aux(&mut tracker, &repo, src_oid, dst_oid).unwrap();
    eprintln!("{res:?}");
    let (src, matches) = match res {
        MappingResult::Skipped { src, next, .. } => (src, next),
        MappingResult::Direct { src, matches } => (src, matches),
        res => panic!("{res:?}"),
    };
    assert_eq!(
        (src.start, src.end),
        (start, end),
        "the source lost precision"
    );
    for m in matches {
        assert!(
            m.end - m.start <= 4 * (end - start),
            "the match lost precision: {}..{} for {start}..{end}",
            m.start,
            m.end
        );
    }
}

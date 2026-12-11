//! Gather most of the common behaviors used to compute a path from an offset

use crate::types::{Childrn as _, WithChildren as _};
use crate::types::{HyperAST, LendT, WithSerialization};

pub fn child_by_name<HAST>(stores: &HAST, x: HAST::IdN, name: &str) -> Option<(HAST::IdN, usize)>
where
    HAST: HyperAST,
{
    let n = stores.resolve(&x);
    for (i, x) in n.children().unwrap().enumerate() {
        let c = stores.resolve(&x);
        let l = {
            use crate::types::LabelStore;
            use crate::types::Labeled;
            stores.label_store().resolve(c.get_label_unchecked())
        };
        if l == name {
            return Some((x, i));
        }
    }
    None
}

pub fn child_at_path<'a, 'store, HAST>(
    stores: &'store HAST,
    mut d: HAST::IdN,
    path: impl Iterator<Item = &'a str>,
) -> Option<HAST::IdN>
where
    HAST: HyperAST,
{
    for name in path {
        if name.trim().is_empty() {
            continue;
        }
        d = child_by_name(stores, d, name)?.0
    }
    Some(d)
}

pub fn child_at_path_with_offsets<'a, 'store, HAST>(
    stores: &'store HAST,
    mut d: HAST::IdN,
    path: impl Iterator<Item = &'a str>,
) -> Option<(HAST::IdN, Vec<usize>)>
where
    HAST: HyperAST,
{
    let mut p = vec![];
    for name in path {
        if name.trim().is_empty() {
            continue;
        }
        let cbn = child_by_name(stores, d, name)?;
        p.push(cbn.1);
        d = cbn.0
    }
    Some((d, p))
}

pub fn child_at_offsets<HAST>(
    stores: &HAST,
    mut d: HAST::IdN,
    path: impl Iterator<Item = HAST::Idx>,
) -> Option<HAST::IdN>
where
    HAST: HyperAST,
{
    for i in path {
        let n = stores.resolve(&d);
        use crate::types::Children;
        d = n.children().unwrap().get(i).unwrap().clone();
    }
    Some(d)
}

/// must be in a file
pub fn resolve_range<'store, HAST>(
    root: HAST::IdN,
    start: usize,
    end: Option<usize>,
    stores: &'store HAST,
) -> (HAST::IdN, Vec<usize>)
where
    HAST: HyperAST,
    for<'t> LendT<'t, HAST>: WithSerialization,
    HAST::IdN: Copy,
{
    let mut offset = 0;
    let mut x = root;
    let mut offsets = vec![];
    let Some(end) = end else {
        // first child starting at or after `start`
        let b = stores.resolve(&x);
        if let Some(cs) = b.children() {
            for (y, child_id) in cs.enumerate() {
                if offset >= start {
                    offsets.push(y);
                    x = child_id;
                    break;
                }
                offset += stores.resolve(&child_id).try_bytes_len().unwrap_or(0);
            }
        }
        return (x, offsets);
    };
    // Go down as long as a child covers the whole range,
    // thus, a range exactly matching a node resolves to that node (or its deepest
    // descendant with the same range) and not to one of its ancestors.
    loop {
        let b = stores.resolve(&x);
        let Some(cs) = b.children() else {
            break;
        };
        let mut child_offset = offset;
        let mut found = None;
        for (y, child_id) in cs.enumerate() {
            let len = stores.resolve(&child_id).try_bytes_len().unwrap_or(0);
            if child_offset > start {
                break;
            }
            if len > 0 && end <= child_offset + len {
                found = Some((y, child_id, child_offset));
                break;
            }
            child_offset += len;
        }
        let Some((y, child_id, child_offset)) = found else {
            break;
        };
        offsets.push(y);
        x = child_id;
        offset = child_offset;
    }
    (x, offsets)
}

/// Prefer using [`hyperast::position::conversions_impls::WithHyperAstPositionConverter::compute_pos_file_and_offset`]
pub fn resolve_path<'store, HAST>(
    stores: &'store HAST,
    root: HAST::IdN,
    file: &str,
    start: usize,
    end: Option<usize>,
) -> (HAST::IdN, Vec<usize>)
where
    HAST: HyperAST,
    for<'t> LendT<'t, HAST>: WithSerialization,
    HAST::IdN: Copy,
{
    let file = file.split("/");
    use crate::position::computing_path::child_at_path_with_offsets;
    let (file_node, path) = child_at_path_with_offsets(stores, root, file).unwrap();
    let (node, offsets_in_file) = resolve_range(file_node, start, end, stores);
    let offsets = path.into_iter().chain(offsets_in_file);
    (node, offsets.collect())
}

use std::fmt::Display;

use super::Space;
use super::util::truncate_label;
use crate::types::{Childrn, NodeId};
use crate::types::{HyperAST, HyperType, LendT, RoleStore};


// TODO replace all SimpleSerializer variants with meta-queries (introduced to serialize TreeSitter queries)

pub type StructureSerializer<'a, 'b, IdN, HAST> =
    SimpleSerializer<'a, IdN, HAST, true, false, false, false>;
pub type LabelSerializer<'a, 'b, IdN, HAST> =
    SimpleSerializer<'a, IdN, HAST, true, true, false, false>;
pub type IdsSerializer<'a, 'b, IdN, HAST> =
    SimpleSerializer<'a, IdN, HAST, false, false, true, false>;
pub type SyntaxSerializer<'a, 'b, IdN, HAST, const SPC: bool = false> =
    SimpleSerializer<'a, IdN, HAST, true, true, false, true, false>;
pub type SyntaxWithIdsSerializer<'a, 'b, IdN, HAST, const SPC: bool = false> =
    SimpleSerializer<'a, IdN, HAST, true, true, true, SPC, false>;
pub type SyntaxWithFieldsSerializer<'a, 'b, IdN, HAST, const SPC: bool = false> =
    SimpleSerializer<'a, IdN, HAST, true, true, true, false, true>;

pub struct SimpleSerializer<
    'a,
    IdN,
    HAST,
    const TY: bool = true,
    const LABELS: bool = false,
    const IDS: bool = false,
    const SPC: bool = false,
    const ROLES: bool = false,
> {
    stores: &'a HAST,
    root: IdN,
}

impl<
    'store,
    IdN,
    HAST,
    const TY: bool,
    const LABELS: bool,
    const IDS: bool,
    const SPC: bool,
    const ROLES: bool,
> SimpleSerializer<'store, IdN, HAST, TY, LABELS, IDS, SPC, ROLES>
{
    pub fn new(stores: &'store HAST, root: IdN) -> Self {
        Self { stores, root }
    }
}

impl<HAST, const TY: bool, const LABELS: bool, const IDS: bool, const SPC: bool> Display
    for SimpleSerializer<'_, HAST::IdN, HAST, TY, LABELS, IDS, SPC, false>
where
    HAST: HyperAST,
    HAST::IdN: std::fmt::Debug,
    HAST::IdN: NodeId<IdN = HAST::IdN>,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.serialize(&self.root, f, 0, &mut Vec::new())
    }
}

impl<HAST, const TY: bool, const LABELS: bool, const IDS: bool, const SPC: bool> Display
    for SimpleSerializer<'_, HAST::IdN, HAST, TY, LABELS, IDS, SPC, true>
where
    HAST: HyperAST,
    HAST::TS: RoleStore,
    HAST::IdN: std::fmt::Debug,
    <HAST::TS as RoleStore>::Role: std::fmt::Display,
    for<'t> LendT<'t, HAST>: crate::types::WithRoles,
    HAST::IdN: NodeId<IdN = HAST::IdN>,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.serialize(&self.root, f)
    }
}

/// One line per node: indentation, node description, padding and the path to the node,
/// the path being the offsets from the root.
fn write_line_with_path(
    out: &mut std::fmt::Formatter<'_>,
    depth: usize,
    node_info: impl std::fmt::Display,
    path: &[usize],
) -> std::fmt::Result {
    /// Column where paths start, unless the line is already longer.
    const PATH_COLUMN: usize = 50;
    let mut line = format!("{}{}", "  ".repeat(depth), node_info);
    let padding = PATH_COLUMN.saturating_sub(line.chars().count());
    line.extend(std::iter::repeat_n(' ', padding));
    let path = path.iter().map(|x| x.to_string()).collect::<Vec<_>>();
    writeln!(out, "{}{}", line, path.join("."))
}

impl<HAST, const TY: bool, const LABELS: bool, const IDS: bool, const SPC: bool>
    SimpleSerializer<'_, HAST::IdN, HAST, TY, LABELS, IDS, SPC, false>
where
    HAST: HyperAST,
    HAST::IdN: std::fmt::Debug,
    HAST::IdN: NodeId<IdN = HAST::IdN>,
{
    /// Spaces are not printed, but they are counted in paths.
    fn serialize(
        &self,
        id: &HAST::IdN,
        out: &mut std::fmt::Formatter<'_>,
        depth: usize,
        path: &mut Vec<usize>,
    ) -> Result<(), std::fmt::Error> {
        use crate::types::{LabelStore, Labeled, NodeStore, WithChildren};
        let node = self.stores.node_store().resolve(id);
        let kind = self.stores.resolve_type(id);
        if kind.is_spaces() {
            return Ok(());
        }
        let label = node.try_get_label().filter(|_| LABELS);
        let children = node.children().filter(|c| !c.is_empty());

        let info = match label {
            Some(label) => {
                let s = self.stores.label_store().resolve(label);
                format!("({}='{}')", kind, truncate_label(s))
            }
            None => format!("({})", kind),
        };
        write_line_with_path(out, depth, info, path)?;

        if let Some(children) = children {
            for (i, child) in children.enumerate() {
                path.push(i);
                self.serialize(&child, out, depth + 1, path)?;
                path.pop();
            }
        }
        Ok(())
    }
}

impl<HAST, const TY: bool, const LABELS: bool, const IDS: bool, const SPC: bool>
    SimpleSerializer<'_, HAST::IdN, HAST, TY, LABELS, IDS, SPC, true>
where
    HAST: HyperAST,
    HAST::TS: RoleStore,
    HAST::IdN: std::fmt::Debug,
    <HAST::TS as RoleStore>::Role: std::fmt::Display,
    for<'t> LendT<'t, HAST>: crate::types::WithRoles,
    HAST::IdN: NodeId<IdN = HAST::IdN>,
{
    fn serialize(
        &self,
        id: &HAST::IdN,
        out: &mut std::fmt::Formatter<'_>,
    ) -> Result<(), std::fmt::Error> {
        use crate::types::LabelStore;
        use crate::types::Labeled;
        use crate::types::NodeStore;
        use crate::types::WithChildren;
        let b = self.stores.node_store().resolve(id);
        let kind = self.stores.resolve_type(id);
        let label = b.try_get_label();
        let children = b.children().filter(|c| !c.is_empty());

        if kind.is_spaces() {
            if SPC {
                let s = self.stores.label_store().resolve(label.unwrap());
                let b: String = Space::format_indentation(s.as_bytes())
                    .iter()
                    .map(|x| x.to_string())
                    .collect();
                write!(out, "(")?;
                if IDS { write!(out, "{:?}", id) } else { Ok(()) }
                    .and_then(|x| if TY { write!(out, "_",) } else { Ok(x) })?;
                if LABELS {
                    write!(out, " {:?}", Space::format_indentation(b.as_bytes()))?;
                }
                write!(out, ")")?;
            }
            return Ok(());
        }

        let w_kind = |out: &mut std::fmt::Formatter<'_>| {
            if IDS { write!(out, "{:?}", id) } else { Ok(()) }
                .and_then(|x| if TY { write!(out, "{}", kind) } else { Ok(x) })
        };

        match (label, children) {
            (None, None) => {
                w_kind(out)?;
            }
            (label, Some(children)) => {
                if let Some(label) = label {
                    let s = self.stores.label_store().resolve(label);
                    if LABELS {
                        write!(out, " {:?}", Space::format_indentation(s.as_bytes()))?;
                    }
                }
                write!(out, "(")?;
                w_kind(out)?;
                let mut i = num::zero();
                for id in children {
                    use crate::types::WithRoles;
                    if let Some(r) = b.role_at::<<HAST::TS as RoleStore>::Role>(i) {
                        write!(out, " {}:", r)?;
                    }
                    write!(out, " ")?;
                    self.serialize(&id, out)?;
                    i += num::one();
                }
                write!(out, ")")?;
            }
            (Some(label), None) => {
                write!(out, "(")?;
                w_kind(out)?;
                if LABELS {
                    let s = self.stores.label_store().resolve(label);
                    write!(out, "='{}'", truncate_label(s))?;
                }
                write!(out, ")")?;
            }
        }
        Ok(())
    }
}


use std::fmt::{Display, Write};
use std::marker::PhantomData;

use super::util::{escape, spaces_text};
use crate::types::{Childrn, NodeId};
use crate::types::{HyperAST, HyperType};


pub struct Json;
pub struct Text;
pub struct Sexp;

pub trait Format {}
impl Format for Json {}
impl Format for Text {}
impl Format for Sexp {}

/// Writes back the code of a subtree.
///
/// Spaces nodes are written if `with_spaces`, nodes without children and label are written as their kind.
pub(super) fn write_text<IdN, HAST>(
    stores: &HAST,
    id: &IdN,
    with_spaces: bool,
    out: &mut dyn Write,
) -> std::fmt::Result
where
    IdN: NodeId<IdN = IdN>,
    HAST: HyperAST<IdN = IdN>,
{
    use crate::types::LabelStore;
    use crate::types::Labeled;
    use crate::types::WithChildren;
    let node = stores.resolve(id);
    let kind = stores.resolve_type(id);
    let label = node.try_get_label();

    if kind.is_spaces() {
        if let (true, Some(label)) = (with_spaces, label) {
            out.write_str(&spaces_text(stores.label_store().resolve(label)))?;
        }
        return Ok(());
    }

    match (label, node.children().filter(|c| !c.is_empty())) {
        (_, Some(children)) => {
            for id in children.iter_children() {
                write_text(stores, &id, with_spaces, out)?;
            }
            Ok(())
        }
        (Some(label), None) => out.write_str(stores.label_store().resolve(label)),
        (None, None) => out.write_str(&kind.to_string()),
    }
}

/// Writes a subtree as JSON, `{"kind":..,"label":..,"children":[..]}`,
/// nodes without children and label are written as the string of their kind.
///
/// Spaces nodes are written as `{"kind":"spaces","label":..}` if `SPC`, skipped otherwise.
pub(super) fn write_json<IdN, HAST, const SPC: bool>(
    stores: &HAST,
    id: &IdN,
    out: &mut dyn Write,
) -> std::fmt::Result
where
    IdN: NodeId<IdN = IdN>,
    HAST: HyperAST<IdN = IdN>,
{
    use crate::types::LabelStore;
    use crate::types::Labeled;
    use crate::types::WithChildren;
    let node = stores.resolve(id);
    let kind = stores.resolve_type(id);
    let label = node.try_get_label();

    if kind.is_spaces() {
        if SPC {
            let text = label.map_or(String::new(), |l| {
                spaces_text(stores.label_store().resolve(l))
            });
            write!(
                out,
                "{{\"kind\":\"spaces\",\"label\":\"{}\"}}",
                escape(&text)
            )?;
        }
        return Ok(());
    }

    let kind = escape(&kind.to_string());
    let children = node.children().filter(|c| !c.is_empty());
    if label.is_none() && children.is_none() {
        return write!(out, "\"{}\"", kind);
    }
    write!(out, "{{\"kind\":\"{}\"", kind)?;
    if let Some(label) = label {
        let s = stores.label_store().resolve(label);
        write!(out, ",\"label\":\"{}\"", escape(s))?;
    }
    if let Some(children) = children {
        out.write_str(",\"children\":[")?;
        let mut first = true;
        for id in children.iter_children() {
            if !SPC && stores.resolve_type(&id).is_spaces() {
                continue;
            }
            if !std::mem::take(&mut first) {
                out.write_str(",")?;
            }
            write_json::<_, _, SPC>(stores, &id, out)?;
        }
        out.write_str("]")?;
    }
    out.write_str("}")
}

pub type JsonSerializer<'a, 'b, IdN, HAST, const SPC: bool> =
    IndentedSerializer<'a, 'b, IdN, HAST, Json, SPC>;
pub type TextSerializer<'a, 'b, IdN, HAST> = IndentedSerializer<'a, 'b, IdN, HAST, Text, true>;

/// Borrows the stores, see [`IndentedSerializer2`] to own them (or any other handle).
pub struct IndentedSerializer<'hast, 'a, IdN, HAST, Fmt: Format = Text, const SPC: bool = false> {
    stores: &'a HAST,
    root: IdN,
    phantom: PhantomData<(&'hast (), Fmt)>,
}

impl<'b, IdN, HAST, Fmt: Format, const SPC: bool> IndentedSerializer<'_, 'b, IdN, HAST, Fmt, SPC> {
    pub fn new(stores: &'b HAST, root: IdN) -> Self {
        Self {
            stores,
            root,
            phantom: PhantomData,
        }
    }
}

impl<IdN, HAST, const SPC: bool> Display for IndentedSerializer<'_, '_, IdN, HAST, Text, SPC>
where
    IdN: NodeId<IdN = IdN>,
    HAST: HyperAST<IdN = IdN>,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write_text(self.stores, &self.root, true, f)
    }
}

impl<IdN, HAST, const SPC: bool> Display for IndentedSerializer<'_, '_, IdN, HAST, Json, SPC>
where
    IdN: NodeId<IdN = IdN>,
    HAST: HyperAST<IdN = IdN>,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write_json::<_, _, SPC>(self.stores, &self.root, f)
    }
}

pub type JsonSerializer2<'a, IdN, HAST, const SPC: bool> =
    IndentedSerializer2<'a, IdN, HAST, Json, SPC>;
pub type TextSerializer2<'a, IdN, HAST> = IndentedSerializer2<'a, IdN, HAST, Text, true>;

/// Owns the stores handle (e.g., a reference or a wrapper),
/// same as [`IndentedSerializer`] otherwise.
pub struct IndentedSerializer2<'hast, IdN, HAST, Fmt: Format = Text, const SPC: bool = false> {
    stores: HAST,
    root: IdN,
    phantom: PhantomData<(&'hast (), Fmt)>,
}

impl<IdN, HAST, Fmt: Format, const SPC: bool> IndentedSerializer2<'_, IdN, HAST, Fmt, SPC> {
    pub fn new(stores: HAST, root: IdN) -> Self {
        Self {
            stores,
            root,
            phantom: PhantomData,
        }
    }
}

impl<IdN, HAST, const SPC: bool> Display for IndentedSerializer2<'_, IdN, HAST, Text, SPC>
where
    IdN: NodeId<IdN = IdN>,
    HAST: HyperAST<IdN = IdN>,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write_text(&self.stores, &self.root, true, f)
    }
}

impl<IdN, HAST, const SPC: bool> Display for IndentedSerializer2<'_, IdN, HAST, Json, SPC>
where
    IdN: NodeId<IdN = IdN>,
    HAST: HyperAST<IdN = IdN>,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write_json::<_, _, SPC>(&self.stores, &self.root, f)
    }
}

/// Not produced by the serializers of this module anymore,
/// still used by the layouter of `hyper_app`.
#[derive(PartialEq, Eq)]
pub enum IndentedAlt {
    FmtError,
    NoIndent,
}
impl From<std::fmt::Error> for IndentedAlt {
    fn from(_: std::fmt::Error) -> Self {
        IndentedAlt::FmtError
    }
}


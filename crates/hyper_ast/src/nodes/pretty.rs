use std::fmt::Display;
use std::marker::PhantomData;

use super::indented::write_text;
use super::util::escape;
use super::{Format, Sexp, Text};
use crate::types::{Childrn, NodeId};
use crate::types::{HyperAST, HyperType};


pub type SexpSerializer<'a, IdN, HAST> = PrettyPrinter<'a, IdN, HAST, Sexp, true>;

pub struct PrettyPrinter<'a, IdN, HAST, Fmt: Format = Text, const SPC: bool = false> {
    stores: &'a HAST,
    root: IdN,
    phantom: PhantomData<Fmt>,
}

impl<'store, IdN, HAST, Fmt: Format, const SPC: bool> PrettyPrinter<'store, IdN, HAST, Fmt, SPC> {
    pub fn new(stores: &'store HAST, root: IdN) -> Self {
        Self {
            stores,
            root,
            phantom: PhantomData,
        }
    }
}

/// The code without spaces.
impl<HAST, const SPC: bool> Display for PrettyPrinter<'_, HAST::IdN, HAST, Text, SPC>
where
    HAST: HyperAST,
    HAST::IdN: NodeId<IdN = HAST::IdN>,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write_text(self.stores, &self.root, false, f)
    }
}

impl<HAST, const SPC: bool> Display for PrettyPrinter<'_, HAST::IdN, HAST, Sexp, SPC>
where
    HAST: HyperAST,
    HAST::IdN: NodeId<IdN = HAST::IdN>,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.serialize(&self.root, 0, f)
    }
}

impl<HAST, const SPC: bool> PrettyPrinter<'_, HAST::IdN, HAST, Sexp, SPC>
where
    HAST: HyperAST,
    HAST::IdN: NodeId<IdN = HAST::IdN>,
{
    /// Spaces are skipped.
    fn serialize(
        &self,
        id: &HAST::IdN,
        indent: usize,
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
            return Ok(());
        }

        match (label, children) {
            (None, None) => {
                write!(out, "\"{}\"", escape(&kind.to_string()))?;
            }
            (label, Some(children)) => {
                write!(out, "({}", escape(&kind.to_string()))?;
                if let Some(label) = label {
                    let s = self.stores.label_store().resolve(label);
                    write!(out, "=\"{}\"", escape(s))?;
                }
                for id in children.iter_children() {
                    if !self.stores.resolve_type(&id).is_spaces() {
                        write!(out, "\n{}", "  ".repeat(indent + 1))?;
                        self.serialize(&id, indent + 1, out)?;
                    }
                }
                write!(out, "\n{})", "  ".repeat(indent))?;
            }
            (Some(label), None) => {
                let s = self.stores.label_store().resolve(label);
                write!(out, "({}=\"{}\")", escape(&kind.to_string()), escape(s))?;
            }
        }
        Ok(())
    }
}


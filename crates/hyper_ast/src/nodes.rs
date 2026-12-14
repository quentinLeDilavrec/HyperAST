use std::fmt::{Debug, Display, Write};
use std::hash::Hash;
use std::marker::PhantomData;

use num::ToPrimitive;

use crate::impact::serialize::{Keyed, MySerialize};
use crate::types::NodeId;
use crate::types::{Childrn, LendT};
use crate::types::{HyperAST, HyperType, RoleStore};

pub trait RefContainer {
    type Result;
    fn check<U: MySerialize + Keyed<usize>>(&self, rf: U) -> Self::Result;
}

pub type HashSize = u32;

// region: Space

#[derive(Hash, PartialEq, Eq, Copy, Clone)]
pub enum Space {
    Space,
    NewLine,
    CariageReturn,
    Tabulation,
    ParentIndentation,
}

/// Short code of each variant, e.g., `Space::NewLine` is `n`.
impl Display for Space {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Space::Space => write!(f, "s"),
            Space::NewLine => write!(f, "n"),
            Space::CariageReturn => write!(f, "r"),
            Space::Tabulation => write!(f, "t"),
            Space::ParentIndentation => write!(f, "0"),
        }
    }
}

impl Debug for Space {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Display::fmt(self, f)
    }
}

impl Space {
    /// Writes the actual whitespace, `p` being the indentation of the parent.
    pub fn fmt<W: Write>(&self, w: &mut W, p: &str) -> std::fmt::Result {
        match self {
            Space::Space => write!(w, " "),
            Space::NewLine => writeln!(w),
            Space::CariageReturn => write!(w, "\r"),
            Space::Tabulation => write!(w, "\t"),
            Space::ParentIndentation => write!(w, "{}", p),
        }
    }

    /// The actual whitespace, except for [`Space::ParentIndentation`] that needs a parent.
    pub fn to_string(&self) -> &str {
        match self {
            Space::Space => " ",
            Space::NewLine => "\n",
            Space::CariageReturn => "\r",
            Space::Tabulation => "\t",
            Space::ParentIndentation => "0",
        }
    }
}

const NL: char = '\n';
const CR: char = '\r';

impl Space {
    fn from_byte(x: u8) -> Option<Space> {
        match x as char {
            ' ' | '\u{000C}' => Some(Space::Space),
            NL => Some(Space::NewLine),
            '\t' => Some(Space::Tabulation),
            CR => Some(Space::CariageReturn),
            _ => None,
        }
    }

    /// Lenient, anything that is not a known whitespace is considered as [`Space::Space`].
    pub fn format_indentation(spaces: &[u8]) -> Vec<Space> {
        spaces
            .iter()
            .map(|x| {
                Self::from_byte(*x).unwrap_or_else(|| {
                    log::debug!("{:?}", *x as char);
                    log::trace!("{:?}", std::str::from_utf8(spaces));
                    Space::Space
                })
            })
            .collect()
    }

    /// Strict, `None` if there is anything else than known whitespaces.
    pub fn try_format_indentation(spaces: &[u8]) -> Option<Vec<Space>> {
        spaces
            .iter()
            .map(|x| {
                let r = Self::from_byte(*x);
                if r.is_none() {
                    log::debug!("{:?}", *x as char);
                }
                r
            })
            .collect()
    }

    /// Replaces, from left to right, each non-overlapping occurrence of `indentation`
    /// in `spaces` by a single [`Space::ParentIndentation`].
    pub fn replace_indentation(indentation: &[Space], spaces: &[Space]) -> Vec<Space> {
        let mut r = Vec::with_capacity(spaces.len());
        let mut i = 0;
        while i < spaces.len() {
            if !indentation.is_empty() && spaces[i..].starts_with(indentation) {
                r.push(Space::ParentIndentation);
                i += indentation.len();
            } else {
                r.push(spaces[i]);
                i += 1;
            }
        }
        r
    }
}

// endregion

// region: CompressedNode

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CompressedNode<NodeId, LabelId, Type> {
    Type(Type),
    Label { label: LabelId, kind: Type },
    Children2 { children: [NodeId; 2], kind: Type },
    Children { children: Box<[NodeId]>, kind: Type },
    Spaces(LabelId),
}

impl<N, L, T> CompressedNode<N, L, T> {
    /// Picks the smallest variant fitting the content.
    ///
    /// NOTE the label is dropped if there are children.
    pub fn new(kind: T, label: Option<L>, children: Vec<N>) -> Self {
        if children.len() == 2 {
            let mut it = children.into_iter();
            Self::Children2 {
                kind,
                children: [it.next().unwrap(), it.next().unwrap()],
            }
        } else if !children.is_empty() {
            Self::Children {
                kind,
                children: children.into_boxed_slice(),
            }
        } else if let Some(label) = label {
            Self::Label { kind, label }
        } else {
            Self::Type(kind)
        }
    }

    fn children_slice(&self) -> &[N] {
        match self {
            CompressedNode::Children2 { children, .. } => children,
            CompressedNode::Children { children, .. } => children,
            _ => &[],
        }
    }
}

impl<N, L, T: HyperType + Copy + Hash + Eq> crate::types::Typed for CompressedNode<N, L, T> {
    type Type = T;

    fn get_type(&self) -> T {
        match self {
            CompressedNode::Type(kind) => *kind,
            CompressedNode::Label { label: _, kind } => *kind,
            CompressedNode::Children2 { children: _, kind } => *kind,
            CompressedNode::Children { children: _, kind } => *kind,
            CompressedNode::Spaces(_) => todo!("what is the generic version of Type::Spaces ?"),
        }
    }
}

impl<N, L: Eq, T> crate::types::Labeled for CompressedNode<N, L, T> {
    type Label = L;

    fn get_label_unchecked(&self) -> &L {
        self.try_get_label().expect("a node with a label")
    }

    fn try_get_label(&self) -> Option<&L> {
        match self {
            CompressedNode::Label { label, kind: _ } => Some(label),
            _ => None,
        }
    }
}

impl<'a, N: Eq + Clone + NodeId<IdN = N>, L, T> crate::types::CLending<'a, u16, N>
    for CompressedNode<N, L, T>
{
    type Children = crate::types::ChildrenSlice<'a, N>;
}

impl<N: Eq + Clone + NodeId<IdN = N>, L, T> crate::types::WithChildren for CompressedNode<N, L, T> {
    type ChildIdx = u16;

    fn child_count(&self) -> Self::ChildIdx {
        self.children_slice().len().to_u16().unwrap()
    }

    fn child(&self, idx: &Self::ChildIdx) -> Option<N> {
        self.children_slice().get(*idx as usize).cloned()
    }

    fn child_rev(&self, idx: &Self::ChildIdx) -> Option<N> {
        let cs = self.children_slice();
        let i = cs.len().checked_sub(1 + *idx as usize)?;
        cs.get(i).cloned()
    }

    fn children(
        &self,
    ) -> Option<crate::types::LendC<'_, Self, Self::ChildIdx, <Self::TreeId as NodeId>::IdN>> {
        Some(self.children_slice().into())
    }
}

impl<N, L, T> crate::types::Node for CompressedNode<N, L, T> {}
impl<N: NodeId + Eq, L, T> crate::types::Stored for CompressedNode<N, L, T> {
    type TreeId = N;
}

impl<N, L, T> crate::types::ErasedHolder for CompressedNode<N, L, T> {
    fn unerase_ref<U: 'static + Send + Sync>(&self, _tid: std::any::TypeId) -> Option<&U> {
        unimplemented!("CompressedNode should be deprecated anyway")
    }
}

impl<N, L, T> crate::store::nodes::PolyglotHolder for CompressedNode<N, L, T> {
    fn lang_id(&self) -> crate::store::nodes::LangId {
        unimplemented!()
    }
}

impl<N: NodeId<IdN = N> + Eq + Clone, L: Eq, T: Copy + Hash + Eq + HyperType> crate::types::Tree
    for CompressedNode<N, L, T>
where
    N::IdN: Copy,
{
    fn has_children(&self) -> bool {
        matches!(
            self,
            CompressedNode::Children2 { .. } | CompressedNode::Children { .. }
        )
    }

    fn has_label(&self) -> bool {
        matches!(self, CompressedNode::Label { .. })
    }
}

// endregion

// region: serialization helpers

pub struct IoOut<W: std::io::Write> {
    stream: W,
}

impl<W: std::io::Write> From<W> for IoOut<W> {
    fn from(stream: W) -> Self {
        Self { stream }
    }
}

impl<W: std::io::Write> std::fmt::Write for IoOut<W> {
    fn write_str(&mut self, s: &str) -> std::fmt::Result {
        self.stream
            .write_all(s.as_bytes())
            .map_err(|_| std::fmt::Error)
    }
}

/// Escapes for JSON strings, also valid in the sexp output.
fn escape(src: &str) -> String {
    let mut escaped = String::with_capacity(src.len());
    let mut utf16_buf = [0u16; 2];
    for c in src.chars() {
        match c {
            ' ' => escaped += " ",
            '\x08' => escaped += "\\b",
            '\x0c' => escaped += "\\f",
            '\n' => escaped += "\\n",
            '\r' => escaped += "\\r",
            '\t' => escaped += "\\t",
            '"' => escaped += "\\\"",
            '\\' => escaped += "\\\\",
            c if c.is_ascii_graphic() => escaped.push(c),
            c => {
                let encoded = c.encode_utf16(&mut utf16_buf);
                for utf16 in encoded {
                    write!(&mut escaped, "\\u{:04X}", utf16).unwrap();
                }
            }
        }
    }
    escaped
}

/// At most 20 chars, followed by `...` if truncated.
fn truncate_label(s: &str) -> String {
    match s.char_indices().nth(20) {
        Some((i, _)) => format!("{}...", &s[..i]),
        None => s.to_string(),
    }
}

/// The actual whitespace of the label of a spaces node.
fn spaces_text(label: &str) -> String {
    Space::format_indentation(label.as_bytes())
        .iter()
        .map(|x| x.to_string())
        .collect()
}

// endregion

// region: SimpleSerializer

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

// endregion

// region: Text and Json serializers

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
fn write_text<IdN, HAST>(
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
fn write_json<IdN, HAST, const SPC: bool>(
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

// endregion

// region: PrettyPrinter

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

// endregion

#[cfg(test)]
mod tests;

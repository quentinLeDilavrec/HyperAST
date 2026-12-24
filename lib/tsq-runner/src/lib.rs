pub mod predicate;

// static const TSQueryError PARENT_DONE = -1;

const PATTERN_DONE_MARKER: u16 = u16::MAX;

// #define MAX_STEP_CAPTURE_COUNT 3
const MAX_STEP_CAPTURE_COUNT: usize = 3;
// #define MAX_NEGATED_FIELD_COUNT 8
// #define MAX_STATE_PREDECESSOR_COUNT 256

mod display;
mod helpers;
mod immediate_preds;
mod indexed;
mod pattern;
mod query;
mod query_cursor;
mod step;
mod subpatterns;
pub mod utils;

mod ffi;
mod ffi_extra;
mod ts_private_bypass;

pub mod default_impls;

pub use tree_sitter::CaptureQuantifier;
pub use tree_sitter::Language;
pub use tree_sitter::Point;
pub use tree_sitter::QueryError;
pub use tree_sitter::QueryErrorKind;
pub use ts_private_bypass::TextPredicateCapture;
pub(crate) use ts_private_bypass::predicate_error;

pub use indexed::CaptureId;
pub use indexed::MappedPatternId;
pub use indexed::PatternId;
pub use indexed::Symbol;

// The `enabled_pattern_map()` accessor is always public, so `EnabledPatternMap`
// must stay nameable without the `from_parts` feature.
pub use indexed::EnabledPatternMap;

/// Types used to build a [`Query`] from raw parts, instead of going through
/// tree-sitter's own compiler (see [`Query::new`]). Only available with the
/// `from_parts` feature, together with [`Query::from_parts`].
#[cfg(feature = "from_parts")]
pub mod from_parts_prelude {
    pub use crate::immediate_preds::ImmediatePredicates;
    pub use crate::indexed::NegatedFields;
    pub use crate::indexed::PatternMap;
    pub use crate::indexed::Patterns;
    pub use crate::indexed::StepId;
    pub use crate::indexed::Steps;
    pub use crate::pattern::PatternEntry;
    pub use crate::pattern::QueryPattern;
    pub use crate::query::CorePredicates;
    pub use crate::query::CoreQuery;
    pub use crate::step::QueryStep;
    pub use crate::step::StepOffset;
}

use std::borrow::Borrow;
use std::collections::VecDeque;
use std::fmt::Debug;
use std::ops::Deref;

pub use utils::ArrayStr;
pub use utils::ZeroSepArrayStr;
pub use utils::ZeroSepArrayStrStatic;

pub type Depth = u32;
pub type Precomps = u16;

pub struct Query {
    // captures: SymbolTable,
    // predicate_values: SymbolTable,
    steps: indexed::Steps,
    pattern_map: indexed::PatternMap,
    patterns: indexed::Patterns,
    step_offsets: Vec<step::StepOffset>,
    negated_fields: indexed::NegatedFields,
    // string_buffer: utils::Array<char>,
    // repeat_symbols_with_rootless_patterns: utils::Array<ffi::TSSymbol>,
    language: *const ffi::TSLanguage,
    wildcard_root_pattern_count: MappedPatternId,

    capture_names: Vec<Box<str>>,
    capture_quantifiers_vec: Vec<Vec<CaptureQuantifier>>,
    text_predicates: predicate::TextPredicateCaptures,
    property_predicates: predicate::PropertyPredicates,
    property_settings: predicate::PropertySettings,
    pub general_predicates: predicate::GeneralPredicates,
    immediate_predicates: Vec<predicate::ImmediateTextPredicate>,
    precomputed_patterns: Option<subpatterns::PrecomputedPatterns>,
    pub used_precomputed: Precomps,
    /// Maps [`PatternId`] (as offset) to [`MappedPatternId`].
    enabled_pattern_map: indexed::EnabledPatternMap,
}

impl Drop for Query {
    fn drop(&mut self) {
        // SAFETY: `language` is an owned reference: `Query::new` copies it out
        // of the compiled raw query (via `CoreQuery::from_raw`), and
        // `Query::from_parts` takes ownership of the reference handed to it.
        // `ts_language_delete` releases it; for the static grammars this is a
        // refcount no-op. NULL is tolerated (e.g. the Miri empty-arrays tests).
        if !self.language.is_null() {
            unsafe { ffi::ts_language_delete(self.language) }
        }
    }
}

impl Clone for Query {
    fn clone(&self) -> Self {
        // SAFETY: `language` is a valid owned reference; `ts_language_copy`
        // bumps the refcount, giving the clone its own reference to release.
        let language = unsafe { ffi::ts_language_copy(self.language) };
        Self {
            steps: self.steps.clone(),
            pattern_map: self.pattern_map.clone(),
            patterns: self.patterns.clone(),
            step_offsets: self.step_offsets.clone(),
            negated_fields: self.negated_fields.clone(),
            language,
            wildcard_root_pattern_count: self.wildcard_root_pattern_count,
            capture_names: self.capture_names.clone(),
            capture_quantifiers_vec: self.capture_quantifiers_vec.clone(),
            text_predicates: self.text_predicates.clone(),
            property_predicates: self.property_predicates.clone(),
            property_settings: self.property_settings.clone(),
            general_predicates: self.general_predicates.clone(),
            immediate_predicates: self.immediate_predicates.clone(),
            precomputed_patterns: self.precomputed_patterns.clone(),
            used_precomputed: self.used_precomputed,
            enabled_pattern_map: self.enabled_pattern_map.clone(),
        }
    }
}

unsafe impl Send for Query {}
unsafe impl Sync for Query {}

#[derive(Clone, Debug)]
pub struct Slice<I> {
    pub offset: I,
    pub length: I,
}

impl<I> Slice<I> {
    pub fn new(offset: I, length: I) -> Self {
        Self { offset, length }
    }
}

impl Query {
    pub fn matches<Cursor: self::Cursor, Node: crate::Node + Clone>(
        &self,
        cursor: Cursor,
    ) -> QueryCursor<'_, Cursor, Node> {
        QueryCursor::<Cursor, _> {
            query: self,
            exec_state: QueryExecState {
                states: vec![],
                capture_list_pool: Default::default(),
                finished_states: Default::default(),
                did_exceed_match_limit: false,
                next_state_id: indexed::StateId::ZERO,
            },
            max_start_depth: u32::MAX,
            depth: 0,
            on_visible_node: cursor.is_visible_at_root(),
            halted: false,
            ascending: false,
            cursor,
            #[cfg(feature = "cursor_counts")]
            status_count: 0,
            #[cfg(feature = "cursor_counts")]
            goto_count: 0,
        }
    }

    /// Match all patterns that starts on cursor current node
    pub fn matches_immediate<Cursor: self::Cursor, N: crate::Node + Clone>(
        &self,
        cursor: Cursor,
    ) -> QueryCursor<'_, Cursor, N> {
        let mut qcursor = self.matches(cursor);
        // can only match patterns starting on provided node
        qcursor.set_max_start_depth(0);
        qcursor
    }

    pub fn _check_preprocessed(&self, pattern_id: usize, precomp: usize) {
        if pattern_id == 0 && self.pattern_map.len() == 1 {
            assert_eq!(
                self.used_precomputed.count_ones() as usize,
                precomp,
                "{:b}",
                self.used_precomputed
            );
        } else {
            for p in self.pattern_map.iter() {
                if p.pattern_index == PatternId::new(pattern_id) {
                    assert_eq!(p.precomputed.count_ones() as usize, precomp);
                }
            }
        }
    }

    pub fn capture_count(&self) -> usize {
        self.capture_names.len()
    }

    fn wildcard_root_pattern_mapped(&self) -> impl Iterator<Item = MappedPatternId> {
        (0..self.wildcard_root_pattern_count.to_usize()).map(|i| MappedPatternId(i as u16))
    }
}

pub struct QueryCursor<'query, Cursor, Node> {
    pub halted: bool,
    pub ascending: bool,
    pub on_visible_node: bool,
    pub cursor: Cursor,
    pub query: &'query Query,
    pub depth: Depth,
    pub max_start_depth: Depth,
    pub exec_state: QueryExecState<Node>,

    #[cfg(feature = "cursor_counts")]
    #[doc(hidden)]
    /// once per call to `tsq_runner::Cursor::current_status()`
    pub status_count: usize,

    #[cfg(feature = "cursor_counts")]
    #[doc(hidden)]
    /// once per successful `tsq_runner::Cursor::goto_*()`
    pub goto_count: usize,
}

pub struct QueryExecState<Node> {
    pub states: Vec<query_cursor::State>,
    capture_list_pool: indexed::CaptureListPool<Node>,
    pub finished_states: VecDeque<query_cursor::State>,
    next_state_id: indexed::StateId,
    // only triggers when there is no more capture list available
    // not triggered by reaching max_start_depth
    pub did_exceed_match_limit: bool,
}

impl<Cursor, N> QueryCursor<'_, Cursor, N> {
    pub fn cursor(&self) -> &Cursor {
        &self.cursor
    }
}

#[derive(Clone)]
pub struct Capture<Node> {
    pub node: Node,
    pub index: CaptureId,
}

impl<Node> Debug for Capture<Node> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.index.to_usize())
    }
}

pub struct QueryMatch<Node> {
    pub pattern_index: PatternId,
    pub captures: indexed::Captures<Node>,
    // id of state
    #[allow(dead_code)] // TODO
    id: indexed::StateId,
}

/// defined in tree_cursor.h
#[repr(C)]
#[derive(Debug, Copy, Clone)]
pub enum TreeCursorStep {
    // TreeCursorStepHidden
    None,
    // TreeCursorStepHidden
    Hidden,
    // TreeCursorStepVisible
    Visible,
}

pub trait WithField {
    type IdF;
}

pub trait CNLending<'a, __ImplBound = &'a Self>: WithField {
    type NR: Node<IdF = Self::IdF> + Clone;
}

pub trait StatusLending<'a, __ImplBound = &'a Self>: WithField {
    type Status: Status<IdF = Self::IdF>;
}

/// Cursor Interface for tree-sitter query executor
pub trait Cursor: for<'a> CNLending<'a> + for<'a> StatusLending<'a> {
    type Node: Clone
        + Node<IdF = <Self as WithField>::IdF>
        + for<'a> TextLending<'a, TP = <<Self as CNLending<'a>>::NR as TextLending<'a>>::TP>;
    /// move to next sibling
    fn goto_next_sibling_internal(&mut self) -> TreeCursorStep;
    /// move to first child
    fn goto_first_child_internal(&mut self) -> TreeCursorStep;
    /// move to parent
    fn goto_parent(&mut self) -> bool;

    fn current_node(&self) -> <Self as CNLending<'_>>::NR;

    fn parent_is_error(&self) -> bool;

    fn current_status(&self) -> <Self as StatusLending<'_>>::Status;

    fn text_provider(&self) -> <Self::Node as TextLending<'_>>::TP;

    fn wont_match(&self, _needed: Precomps) -> bool {
        false
    }
    fn is_visible_at_root(&self) -> bool {
        true
    }
    fn has_parent(&self) -> bool;
    fn persist(&self) -> Self::Node;
    fn persist_parent(&self) -> Option<Self::Node>;
}

pub trait Status {
    type IdF;
    fn has_later_siblings(&self) -> bool;
    fn has_later_named_siblings(&self) -> bool;
    fn can_have_later_siblings_with_this_field(&self) -> bool;
    fn field_id(&self) -> Self::IdF;
    fn has_supertypes(&self) -> bool;
    fn contains_supertype(&self, sym: Symbol) -> bool;
}

pub trait TextLending<'a> {
    type TP: Copy;
}

pub trait Node: for<'a> TextLending<'a> + Clone + PartialEq {
    type IdF;

    fn symbol(&self) -> Symbol;

    fn is_named(&self) -> bool;
    fn str_symbol(&self) -> &str;

    fn start_point(&self) -> crate::Point;

    fn has_child_with_field_id(&self, field_id: Self::IdF) -> bool;

    /// Returns true when (the source code represented by) `self` is textually isomorphic to (the source code represented by) `other`, otherwise false.
    /// Equivalent to:
    /// ```ignore
    /// self.text_equal(text_provider, other.text(text_provider))
    /// ```
    /// In case subtrees are already deduplicated (based on their isomorphicity) then it is a simple reference comparison.
    /// For example, this optimization applies to Git Objects because they are content addressed.
    fn equal(&self, other: &Self, text_provider: <Self as TextLending<'_>>::TP) -> bool;

    /// Natural ordering over the position of source code elements (represented by `self` and `other`)
    fn compare(&self, other: &Self) -> std::cmp::Ordering;
    fn text<'s, 'l>(&'s self, text_provider: <Self as TextLending<'l>>::TP) -> BiCow<'s, 'l, str>;
    fn text_equal(
        &self,
        text_provider: <Self as TextLending<'_>>::TP,
        other: impl Iterator<Item = u8>,
    ) -> bool {
        self.text(text_provider)
            .deref()
            .as_bytes()
            .iter()
            .copied()
            .eq(other)
    }
}

pub enum BiCow<'a, 'b, T: ?Sized + 'a + 'b>
where
    T: ToOwned,
{
    A(&'a T),
    B(&'b T),
    Owned(<T as ToOwned>::Owned),
}

impl<'a, 'b, T: ?Sized + 'a + 'b + Eq> Eq for BiCow<'a, 'b, T> where T: ToOwned {}

impl<T: ?Sized + PartialEq> PartialEq for BiCow<'_, '_, T>
where
    T: ToOwned,
{
    fn eq(&self, other: &Self) -> bool {
        self.deref() == other.deref()
    }
}

impl<'a, 'b, T: ?Sized + 'a + 'b> std::ops::Deref for BiCow<'a, 'b, T>
where
    T: ToOwned,
    T::Owned: Borrow<T>,
{
    type Target = T;
    fn deref(&self) -> &Self::Target {
        match self {
            BiCow::A(s) => s,
            BiCow::B(s) => s,
            BiCow::Owned(s) => s.borrow(),
        }
    }
}

impl<'a, T> TextLending<'a> for &T
where
    T: TextLending<'a>,
{
    type TP = T::TP;
}

impl<T> Node for &T
where
    T: Node,
{
    type IdF = T::IdF;

    fn symbol(&self) -> Symbol {
        (*self).symbol()
    }

    fn is_named(&self) -> bool {
        (*self).is_named()
    }

    fn str_symbol(&self) -> &str {
        (*self).str_symbol()
    }

    fn start_point(&self) -> crate::Point {
        (*self).start_point()
    }

    fn has_child_with_field_id(&self, field_id: Self::IdF) -> bool {
        (*self).has_child_with_field_id(field_id)
    }

    fn equal(&self, other: &Self, text_provider: <Self as TextLending<'_>>::TP) -> bool {
        (*self).equal(other, text_provider)
    }

    fn compare(&self, other: &Self) -> std::cmp::Ordering {
        (*self).compare(other)
    }

    fn text<'s, 'l>(&'s self, text_provider: <Self as TextLending<'l>>::TP) -> BiCow<'s, 'l, str> {
        (*self).text(text_provider)
    }
}

impl<Cursor: self::Cursor> Iterator for QueryCursor<'_, Cursor, Cursor::Node>
where
    for<'a> <<Cursor as StatusLending<'a>>::Status as Status>::IdF: Into<u16> + From<u16>,
{
    type Item = QueryMatch<Cursor::Node>;

    fn next(&mut self) -> Option<Self::Item> {
        loop {
            let result = self.next_match()?;
            if result.satisfies_text_predicates(
                self.cursor.text_provider(),
                self.query
                    .text_predicates_for_pattern_id(result.pattern_index),
            ) {
                return Some(result);
            }
        }
    }
}

#[doc(hidden)]
pub static mut ELAPSED_STATUS: std::time::Duration = std::time::Duration::ZERO;

impl<Node: self::Node> QueryMatch<Node> {
    pub(crate) fn satisfies_text_predicates<'a, 'b, 's: 'l, 'l, T: 'a + AsRef<str>>(
        &'s self,
        text_provider: <Node as TextLending<'l>>::TP,
        mut text_predicates: impl Iterator<Item = &'a TextPredicateCapture<T>>,
    ) -> bool {
        text_predicates.all(|predicate| match predicate {
            TextPredicateCapture::EqCapture(left, right, is_positive, match_all_nodes) => {
                // WARN slightly different sem as we compare nodes structurally and not textually
                // bad for comparing the name of a type ref with the name of a variable ref
                let nodes_1 = self.nodes_for_capture_index(*left);
                let mut nodes_2 = self.nodes_for_capture_index(*right);
                for node1 in nodes_1 {
                    let Some(node2) = nodes_2.next() else {
                        return false;
                    };
                    let comp = node1.equal(node2, text_provider);
                    if comp != *is_positive && *match_all_nodes {
                        return false;
                    }
                    if comp == *is_positive && !*match_all_nodes {
                        return true;
                    }
                }
                nodes_2.next().is_none()
            }
            TextPredicateCapture::EqString(left, right, is_positive, match_all_nodes) => {
                let nodes = self.nodes_for_capture_index(*left);
                let s = right.as_ref().as_bytes();
                for node in nodes {
                    let comp = node.text_equal(text_provider, s.iter().copied());
                    if comp != *is_positive && *match_all_nodes {
                        return false;
                    }
                    if comp == *is_positive && !*match_all_nodes {
                        return true;
                    }
                }
                true
            }
            TextPredicateCapture::MatchString(i, r, is_positive, match_all_nodes) => {
                let nodes = self.nodes_for_capture_index(*i);
                for node in nodes {
                    let text = node.text(text_provider);
                    let text = text.as_bytes();
                    let is_positive_match = r.is_match(text);
                    if is_positive_match != *is_positive && *match_all_nodes {
                        return false;
                    }
                    if is_positive_match == *is_positive && !*match_all_nodes {
                        return true;
                    }
                }
                true
            }
            TextPredicateCapture::AnyString(i, v, is_positive) => {
                let nodes = self.nodes_for_capture_index(*i);
                for node in nodes {
                    let text = node.text(text_provider);
                    let text = text.as_bytes();
                    if (v.iter().any(|s| text == s.as_ref().as_bytes())) != *is_positive {
                        return false;
                    }
                }
                true
            }
        })
    }

    pub fn nodes_for_capture_index(&self, index: CaptureId) -> impl Iterator<Item = &Node> {
        self.captures.nodes_for_capture_index(index)
    }
}

/// returns marker of a `tree_sitter::Language`,
/// either TreeSitter::Metadata or a hash of some markers
/// NOTE the hash is an approximation
///
/// TIP save the result and use it to check if you might have a language incompatibility
pub fn language_marker(language: &tree_sitter::Language) -> u64 {
    use std::hash::{BuildHasher, BuildHasherDefault, DefaultHasher, Hasher};
    let metadata = language.metadata();
    if let Some(metadata) = metadata {
        ((metadata.major_version as u64) << 16)
            + ((metadata.minor_version as u64) << 8)
            + metadata.patch_version as u64
    } else {
        let mut h = BuildHasherDefault::<DefaultHasher>::default().build_hasher();
        h.write_usize(language.abi_version());
        h.write_usize(language.node_kind_count());
        for i in 0..language.node_kind_count() {
            h.write(language.node_kind_for_id(i as u16).unwrap().as_bytes())
        }
        h.write_usize(language.field_count());
        for i in 0..language.field_count() {
            h.write(language.field_name_for_id(i as u16).unwrap().as_bytes())
        }
        h.finish()
    }
}

#[test]
fn test_issue_missing_last_child_before_ts_0_26() {
    let meta_simp: &str = r#"(named_node
    (identifier) (#EQ? "cast_expression")
    .
) @rm.all.full"#;

    let meta_simp = Query::new(meta_simp, tree_sitter_query::language()).unwrap();
    println!("{}", meta_simp);
    let s = meta_simp.steps.iter().nth(1).unwrap();
    assert!(s.is_last_child());
}

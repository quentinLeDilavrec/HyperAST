//! Mirrors of tree-sitter's *private* C structs (`lib/src/query.c`, `lib/src/tree_cursor.h`).
//!
//! None of these are part of tree-sitter's public ABI, they can change in any release,
//! **including patch releases**. They were last checked against `tree-sitter = 0.26.13`.
//! (Compared to `0.25`, `QueryStep.alternative_is_immediate` became `is_inside_alternation`
//! and a new `alternative_is_skip` flag was added.)
//!
//! To keep this from silently going wrong:
//! - `build.rs` compiles a probe including tree-sitter's actual `query.c`, and generates const
//!   assertions on the size, alignment and offsets of every mirrored struct (and on the position
//!   of the bit-fields of `QueryStep`), so a layout change is a compile error,
//!   (the list of mirrored structs/fields is in `build.rs`, keep it in sync with this file)
//! - the `tests` module at the bottom cross-checks the mirrored data against tree-sitter's
//!   public API on real queries, run it whenever bumping `tree-sitter`.
use crate::ffi;
const MAX_STEP_CAPTURE_COUNT: usize = 3;

/// `typedef Array(uint8_t) CaptureQuantifiers;`
pub(crate) type CaptureQuantifiers = super::utils::Array<u8>;

/// ```c
/// typedef struct {
///   Slice steps;
///   Slice predicate_steps;
///   uint32_t start_byte;
///   uint32_t end_byte;
///   bool is_non_local;
/// } QueryPattern;
/// ```
#[repr(C)]
#[derive(Debug)]
pub(crate) struct QueryPattern {
    pub(crate) steps: super::utils::Slice,
    pub(crate) predicate_steps: super::utils::Slice,
    pub(crate) start_byte: u32,
    pub(crate) end_byte: u32,
    pub(crate) is_non_local: bool,
}

/// ```c
/// typedef struct {
///   uint16_t step_index;
///   uint16_t pattern_index;
///   bool is_rooted;
/// } PatternEntry;
/// ```
#[repr(C)]
pub(crate) struct TSPatternEntry {
    pub(crate) step_index: u16,
    pub(crate) pattern_index: u16,
    pub(crate) is_rooted: bool,
}

/// ```c
/// typedef struct {
///   TSSymbol symbol;
///   TSSymbol supertype_symbol;
///   TSFieldId field;
///   uint16_t capture_ids[MAX_STEP_CAPTURE_COUNT];
///   uint16_t depth;
///   uint16_t alternative_index;
///   uint16_t negated_field_list_id;
///   bool is_named: 1;
///   bool is_immediate: 1;
///   bool is_last_child: 1;
///   bool is_pass_through: 1;
///   bool is_dead_end: 1;
///   bool is_inside_alternation: 1;
///   bool contains_captures: 1;
///   bool root_pattern_guaranteed: 1;
///   bool parent_pattern_guaranteed: 1;
///   bool is_missing: 1;
///   bool alternative_is_skip: 1;
/// } QueryStep;
/// ```
///
/// NOTE the bit-field layout is implementation defined in C,
/// the accessors assume the usual little endian, LSB first, allocation.
/// The position of each flag is checked against the C compiler at build time,
/// see the bit-field probes in [`build.rs`](../build.rs) (the `STEP_FLAGS` list),
/// a different allocation is a compile error.
#[repr(C)]
#[derive(Clone)]
pub(crate) struct TSQueryStep {
    pub(crate) symbol: ffi::TSSymbol,
    pub(crate) supertype_symbol: ffi::TSSymbol,
    pub(crate) field: ffi::TSFieldId,
    pub(crate) capture_ids: [u16; MAX_STEP_CAPTURE_COUNT],
    pub(crate) depth: u16,
    pub(crate) alternative_index: u16,
    pub(crate) negated_field_list_id: u16,
    /// bitfield corresponding to the 11 following flags (in order, from the least significant bit)
    /// The 5 remaining bits are padding that tree-sitter does not initialize, never read them.
    ///
    /// NOTE cannot use one bit attrs in rust without using macro,
    /// and even then it cannot be accessed like an attribute
    pub(crate) bit_field: u16,
    // is_named: bool,
    // is_immediate: bool,
    // is_last_child: bool,
    // is_pass_through: bool,
    // is_dead_end: bool,
    // is_inside_alternation: bool,
    // contains_captures: bool,
    // root_pattern_guaranteed: bool,
    // parent_pattern_guaranteed: bool,
    // is_missing: bool,
    // alternative_is_skip: bool,
}

impl std::fmt::Debug for TSQueryStep {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("TSQueryStep")
            .field("symbol", &self.symbol)
            .field("supertype_symbol", &self.supertype_symbol)
            .field("field", &self.field)
            .field("capture_ids", &self.capture_ids)
            .field("depth", &self.depth)
            .field("alternative_index", &self.alternative_index)
            .field("negated_field_list_id", &self.negated_field_list_id)
            .field("is_named", &self.is_named())
            .field("is_immediate", &self.is_immediate())
            .field("is_last_child", &self.is_last_child())
            .field("is_pass_through", &self.is_pass_through())
            .field("is_dead_end", &self.is_dead_end())
            .field("is_inside_alternation", &self.is_inside_alternation())
            .field("contains_captures", &self.contains_captures())
            .field("root_pattern_guaranteed", &self.root_pattern_guaranteed())
            .field(
                "parent_pattern_guaranteed",
                &self.parent_pattern_guaranteed(),
            )
            .field("is_missing", &self.is_missing())
            .field("alternative_is_skip", &self.alternative_is_skip())
            .finish()
    }
}

impl TSQueryStep {
    const IS_NAMED: u16 = 1 << 0;
    const IS_IMMEDIATE: u16 = 1 << 1;
    const IS_LAST_CHILD: u16 = 1 << 2;
    const IS_PASS_THROUGH: u16 = 1 << 3;
    const IS_DEAD_END: u16 = 1 << 4;
    const IS_INSIDE_ALTERNATION: u16 = 1 << 5;
    const CONTAINS_CAPTURES: u16 = 1 << 6;
    const ROOT_PATTERN_GUARANTEED: u16 = 1 << 7;
    const PARENT_PATTERN_GUARANTEED: u16 = 1 << 8;
    const IS_MISSING: u16 = 1 << 9;
    const ALTERNATIVE_IS_SKIP: u16 = 1 << 10;

    pub(crate) fn is_named(&self) -> bool {
        // (for_statement
        //      init: (expression) @init
        //      condition: (_) @condition
        //      update: (_) @update
        //      body: (_) @body) @stmt @__tsg__full_match
        // query steps:
        //   0: {symbol: for_statement, contains_captures} bitfield: 1000000,
        //   1: {symbol: expression/*, contains_captures, field: init} bitfield: 1000000,
        //   2: {symbol: *, named, contains_captures, field: condition} bitfield: 1000001,
        //   3: {symbol: *, named, contains_captures, field: update} bitfield: 1000001,
        //   4: {symbol: *, named, contains_captures, field: body} bitfield: 1000001,
        //   5: {DONE, root_pattern_guaranteed, parent_pattern_guaranteed} bitfield: 110000000,
        self.bit_field & Self::IS_NAMED != 0
    }
    pub(crate) fn is_immediate(&self) -> bool {
        self.bit_field & Self::IS_IMMEDIATE != 0
    }
    pub(crate) fn is_last_child(&self) -> bool {
        self.bit_field & Self::IS_LAST_CHILD != 0
    }
    pub(crate) fn is_pass_through(&self) -> bool {
        self.bit_field & Self::IS_PASS_THROUGH != 0
    }
    pub(crate) fn is_dead_end(&self) -> bool {
        self.bit_field & Self::IS_DEAD_END != 0
    }
    /// Only written by tree-sitter on the pass through steps of quantifiers (`+` and `*`),
    /// see the `QueryStep` docs in `query.c`.
    pub(crate) fn is_inside_alternation(&self) -> bool {
        self.bit_field & Self::IS_INSIDE_ALTERNATION != 0
    }
    pub(crate) fn contains_captures(&self) -> bool {
        self.bit_field & Self::CONTAINS_CAPTURES != 0
    }
    pub(crate) fn root_pattern_guaranteed(&self) -> bool {
        self.bit_field & Self::ROOT_PATTERN_GUARANTEED != 0
    }
    pub(crate) fn parent_pattern_guaranteed(&self) -> bool {
        self.bit_field & Self::PARENT_PATTERN_GUARANTEED != 0
    }
    /// NOTE not (yet) taken into account by HyperAST's own query matching.
    pub(crate) fn is_missing(&self) -> bool {
        self.bit_field & Self::IS_MISSING != 0
    }
    /// The `alternative_index` of this step is the forward skip of a `?` or `*` quantifier.
    pub(crate) fn alternative_is_skip(&self) -> bool {
        self.bit_field & Self::ALTERNATIVE_IS_SKIP != 0
    }
}

/// ```c
/// typedef struct {
///   uint32_t byte_offset;
///   uint16_t step_index;
/// } StepOffset;
/// ```
#[repr(C)]
#[derive(Debug)]
pub(crate) struct TSStepOffset {
    pub(crate) byte_offset: u32,
    pub(crate) step_index: u16,
}

/// ```c
/// struct TSQuery {
///   SymbolTable captures;
///   SymbolTable predicate_values;
///   Array(CaptureQuantifiers) capture_quantifiers;
///   Array(QueryStep) steps;
///   Array(PatternEntry) pattern_map;
///   Array(TSQueryPredicateStep) predicate_steps;
///   Array(QueryPattern) patterns;
///   Array(StepOffset) step_offsets;
///   Array(TSFieldId) negated_fields;
///   Array(char) string_buffer;
///   Array(TSSymbol) repeat_symbols_with_rootless_patterns;
///   const TSLanguage *language;
///   uint16_t wildcard_root_pattern_count;
/// };
/// ```
#[repr(C)]
pub struct TSQuery {
    pub(crate) captures: crate::utils::SymbolTable,
    pub(crate) predicate_values: crate::utils::SymbolTable,
    pub(crate) capture_quantifiers: super::utils::Array<CaptureQuantifiers>,
    pub(crate) steps: super::utils::Array<TSQueryStep>,
    pub(crate) pattern_map: super::utils::Array<TSPatternEntry>,
    pub(crate) predicate_steps: super::utils::Array<ffi::TSQueryPredicateStep>,
    pub(crate) patterns: super::utils::Array<QueryPattern>,
    pub(crate) step_offsets: super::utils::Array<TSStepOffset>,
    pub(crate) negated_fields: super::utils::Array<ffi::TSFieldId>,
    pub(crate) string_buffer: super::utils::Array<std::ffi::c_char>,
    pub(crate) repeat_symbols_with_rootless_patterns: super::utils::Array<ffi::TSSymbol>,
    pub(crate) language: *const ffi::TSLanguage,
    pub(crate) wildcard_root_pattern_count: u16,
}

unsafe extern "C" {
    /// defined in tree_cursor.h
    pub(crate) fn ts_tree_cursor_current_status(
        self_: *const ffi::TSTreeCursor,
        field_id: *mut ffi::TSFieldId,
        has_later_siblings: *mut bool,
        has_later_named_siblings: *mut bool,
        can_have_later_siblings_with_this_field: *mut bool,
        supertypes: *mut ffi::TSSymbol,
        // unsigned *
        supertype_count: *mut std::os::raw::c_uint,
    ) -> crate::TreeCursorStep;

    /// defined in tree_cursor.h
    pub(crate) fn ts_tree_cursor_goto_next_sibling_internal(
        self_: *mut ffi::TSTreeCursor,
    ) -> crate::TreeCursorStep;

    /// defined in tree_cursor.h
    pub(crate) fn ts_tree_cursor_goto_first_child_internal(
        self_: *mut ffi::TSTreeCursor,
    ) -> crate::TreeCursorStep;

    /// defined in tree_cursor.h
    pub(crate) fn ts_tree_cursor_parent_node(self_: *const ffi::TSTreeCursor) -> ffi::TSNode;
}

// Sizes, alignments and offsets of all the mirrors above (and bit positions of the flags of
// `TSQueryStep`), compared to the ones of the C structs in tree-sitter's sources.
// Generated by `build.rs`, which asks a C compiler for the values.
// A mismatch is a compile error pointing at the offending struct/field.
include!(concat!(env!("OUT_DIR"), "/c_layout.rs"));

// The tree-sitter rust bindings wrap the raw types in newtypes, that we cast to and from.
// Only `Node` is `repr(transparent)`, for `TreeCursor` it is only true in practice.
const _: () = {
    use std::mem::{align_of, size_of};
    assert!(size_of::<tree_sitter::Node<'static>>() == size_of::<ffi::TSNode>());
    assert!(align_of::<tree_sitter::Node<'static>>() == align_of::<ffi::TSNode>());
    assert!(size_of::<tree_sitter::TreeCursor<'static>>() == size_of::<ffi::TSTreeCursor>());
    assert!(align_of::<tree_sitter::TreeCursor<'static>>() == align_of::<ffi::TSTreeCursor>());
};

#[cfg(test)]
mod tests {
    //! Cross-check the mirrors against what tree-sitter's *public* API reports for the same
    //! queries. If one of these fail after a tree-sitter bump, the mirrored layout is outdated.
    use super::*;

    fn raw(source: &str) -> (tree_sitter::Language, *mut ffi::TSQuery) {
        let language: tree_sitter::Language = tree_sitter_java::language();
        let q = crate::helpers::init_tsquery(source, language.clone()).unwrap();
        (language, q)
    }

    fn mirror<'a>(q: *mut ffi::TSQuery) -> &'a TSQuery {
        unsafe { &*q.cast::<TSQuery>() }
    }

    fn name(t: &crate::utils::SymbolTable, i: u16) -> String {
        let s = t.symbol_table_name_for_id(i);
        let s: Vec<u8> = s.iter().map(|c| *c as u8).collect();
        String::from_utf8(s).unwrap()
    }

    const SRC: &str = r#"
(method_declaration name: (identifier) @n (#eq? @n "foo") (#set! key "val")) @m
(block . (expression_statement) @first .)
[(identifier) @x (type_identifier) @x]
(class_declaration !name)
(_) @wild
(identifier) (#match? "a+")
"#;

    #[test]
    fn query_header_matches_public_api() {
        let (language, q) = raw(SRC);
        let m = mirror(q);
        unsafe {
            assert_eq!(m.language, language.into_raw());
            let pattern_count = ffi::ts_query_pattern_count(q) as usize;
            assert_eq!(m.patterns.len(), pattern_count);
            assert_eq!(m.captures.len(), ffi::ts_query_capture_count(q) as usize);
            assert_eq!(
                m.predicate_values.len(),
                ffi::ts_query_string_count(q) as usize
            );
            assert_eq!(m.capture_quantifiers.len(), pattern_count);
            // wildcard rooted patterns are sorted first in the pattern map
            let wild = m.wildcard_root_pattern_count as usize;
            assert!(wild >= 1);
            assert!(m.pattern_map[..wild].iter().all(|e| {
                m.steps[e.step_index as usize].symbol == 0 // WILDCARD_SYMBOL
            }));
            assert!(
                m.pattern_map[wild..]
                    .iter()
                    .all(|e| { m.steps[e.step_index as usize].symbol != 0 })
            );

            for i in 0..m.captures.len() {
                let mut len = 0;
                let p = ffi::ts_query_capture_name_for_id(q, i as u32, &mut len);
                let expected = std::slice::from_raw_parts(p.cast::<u8>(), len as usize);
                assert_eq!(name(&m.captures, i as u16).as_bytes(), expected);
            }
            for i in 0..m.predicate_values.len() {
                let mut len = 0;
                let p = ffi::ts_query_string_value_for_id(q, i as u32, &mut len);
                let expected = std::slice::from_raw_parts(p.cast::<u8>(), len as usize);
                assert_eq!(name(&m.predicate_values, i as u16).as_bytes(), expected);
            }
            ffi::ts_query_delete(q);
        }
    }

    #[test]
    fn patterns_match_public_api() {
        let (_, q) = raw(SRC);
        let m = mirror(q);
        unsafe {
            for (i, p) in m.patterns.iter().enumerate() {
                let i32_ = i as u32;
                assert_eq!(p.start_byte, ffi::ts_query_start_byte_for_pattern(q, i32_));
                assert_eq!(p.end_byte, ffi::ts_query_end_byte_for_pattern(q, i32_));
                assert_eq!(p.is_non_local, ffi::ts_query_is_pattern_non_local(q, i32_));
                assert!((p.start_byte as usize) < SRC.len() && p.start_byte < p.end_byte);

                let mut count = 0;
                let preds = ffi::ts_query_predicates_for_pattern(q, i32_, &mut count);
                assert_eq!(p.predicate_steps.length, count);
                let expected = &m.predicate_steps[p.predicate_steps.offset as usize..]
                    [..p.predicate_steps.length as usize];
                if count > 0 {
                    assert!(std::ptr::eq(preds, expected.as_ptr()));
                }
                assert!(
                    p.steps.offset as usize + p.steps.length as usize <= m.steps.len()
                        || p.steps.length == 0
                );
            }
            // `pattern_map` entries point inside `steps` / `patterns`.
            for e in m.pattern_map.iter() {
                assert!((e.step_index as usize) < m.steps.len());
                assert!((e.pattern_index as usize) < m.patterns.len());
                assert_eq!(
                    e.is_rooted,
                    ffi::ts_query_is_pattern_rooted(q, e.pattern_index as u32)
                );
            }
            // Sorted by first step symbol, after the wildcard ones
            let non_wild = &m.pattern_map[m.wildcard_root_pattern_count as usize..];
            assert!(
                non_wild
                    .windows(2)
                    .all(|w| m.steps[w[0].step_index as usize].symbol
                        <= m.steps[w[1].step_index as usize].symbol)
            );
            for o in m.step_offsets.iter() {
                assert!((o.step_index as usize) < m.steps.len());
                assert!((o.byte_offset as usize) < SRC.len());
            }
            ffi::ts_query_delete(q);
        }
    }

    #[test]
    fn capture_quantifiers_stride() {
        let (_, q) = raw(SRC);
        let m = mirror(q);
        unsafe {
            for (i, quants) in m.capture_quantifiers.iter().enumerate() {
                // each element is itself an `Array(uint8_t)` (16 bytes, not a `Vec`),
                // it holds the quantifiers of the captures used by the pattern,
                // the other ones being implicitly `Zero`.
                assert!(quants.len() <= m.captures.len());
                for j in 0..m.captures.len() {
                    let expected = ffi::ts_query_capture_quantifier_for_id(q, i as u32, j as u32);
                    let found = quants.as_slice().get(j).copied().unwrap_or(0);
                    assert_eq!(found as u32, expected, "pattern {i} capture {j}");
                }
            }
            ffi::ts_query_delete(q);
        }
    }

    fn step_flags(s: &TSQueryStep) -> u16 {
        s.bit_field
    }

    /// Checks every flag individually against queries that are known to set it.
    #[test]
    fn step_flags_positions() {
        let java: tree_sitter::Language = tree_sitter_java::language();
        let steps_of = |src: &str| {
            let q = crate::helpers::init_tsquery(src, java.clone()).unwrap();
            let steps = mirror(q).steps.iter().cloned().collect::<Vec<_>>();
            unsafe { ffi::ts_query_delete(q) };
            steps
        };
        let ident = java.id_for_node_kind("identifier", true);
        let block = java.id_for_node_kind("block", true);
        let method = java.id_for_node_kind("method_declaration", true);
        let name_field = java.field_id_for_name("name").unwrap().get();

        // plain steps, symbol, field, depth, capture ids, named
        let s = steps_of("(method_declaration name: (identifier) @n)");
        assert_eq!(s[0].symbol, method);
        assert_eq!((s[0].depth, s[0].field), (0, 0));
        assert_eq!(
            (s[1].symbol, s[1].field, s[1].depth),
            (ident, name_field, 1)
        );
        assert!(s[0].contains_captures() && s[1].contains_captures());
        assert!(!s[0].is_named() && !s[1].is_named());
        // `is_named` is only for named wildcards
        let w = steps_of("(_) @w");
        assert!(w[0].is_named() && w[0].symbol == 0);
        let w = steps_of("_ @w");
        assert!(!w[0].is_named() && w[0].symbol == 0);
        assert_eq!(s[1].capture_ids[0], 0);
        assert_eq!(s[1].capture_ids[1], u16::MAX);
        assert_eq!(s[1].capture_ids[2], u16::MAX);
        assert!(!s[1].is_immediate() && !s[1].is_last_child());
        assert_eq!(s[1].alternative_index, u16::MAX);
        // DONE
        let done = s.last().unwrap();
        // PATTERN_DONE_MARKER
        assert_eq!(done.depth, u16::MAX);
        assert!(done.root_pattern_guaranteed() || done.parent_pattern_guaranteed());
        assert!(!done.is_named() && !done.is_missing());

        // anchors
        let s = steps_of("(block . (expression_statement) .)");
        assert_eq!(s[0].symbol, block);
        assert!(s[1].is_immediate());
        assert!(s[1].is_last_child());
        assert!(!s[0].is_immediate() && !s[0].is_last_child());

        // alternation, dead ends and pass through
        let s = steps_of("[(identifier) (type_identifier)] @x");
        assert!(s.iter().any(|s| s.alternative_index != u16::MAX));
        assert!(s.iter().any(|s| s.is_dead_end()));

        // quantifier
        // `+` and `*` both add a pass through step looping back
        for q in [
            "(block (expression_statement)* @e)",
            "(block (expression_statement)+ @e)",
        ] {
            let s = steps_of(q);
            assert!(s.iter().any(|s| s.alternative_index != u16::MAX));
            assert!(s.iter().any(|s| s.is_pass_through()), "{s:#?}");
            assert!(s.iter().all(|s| !s.is_inside_alternation()), "{s:#?}");
        }
        // `*` and `?` flag the step whose alternative is the forward skip
        for q in [
            "(block (expression_statement)* @e)",
            "(block (expression_statement)? @e)",
        ] {
            let s = steps_of(q);
            let skips: Vec<_> = s.iter().filter(|s| s.alternative_is_skip()).collect();
            assert_eq!(skips.len(), 1, "{s:#?}");
            assert_ne!(skips[0].alternative_index, u16::MAX);
        }
        let s = steps_of("(block (expression_statement)+ @e)");
        assert!(s.iter().all(|s| !s.alternative_is_skip()), "{s:#?}");
        // quantifiers in an alternation are flagged
        let s = steps_of("[(block (expression_statement)+ @e) (identifier)]");
        assert!(
            s.iter()
                .any(|s| s.is_pass_through() && s.is_inside_alternation()),
            "{s:#?}"
        );
        let s = steps_of("(block (expression_statement) @e)");
        assert!(s.iter().all(|s| !s.is_pass_through()
            && !s.is_inside_alternation()
            && !s.alternative_is_skip()));

        // negated fields
        let q = crate::helpers::init_tsquery("(class_declaration !name)", java.clone()).unwrap();
        let m = mirror(q);
        assert!(m.steps.iter().any(|s| s.negated_field_list_id != 0));
        assert!(m.negated_fields.iter().any(|f| *f == name_field));
        unsafe { ffi::ts_query_delete(q) };

        // is_missing
        let s = steps_of("(MISSING identifier)");
        let missing = s.iter().find(|s| s.is_missing()).expect("a missing step");
        assert_eq!(missing.symbol, ident);
        // (the position of the bit is checked against the C compiler in `build.rs`)
        assert_ne!(step_flags(missing) & TSQueryStep::IS_MISSING, 0);
        let s = steps_of("(identifier)");
        assert!(s.iter().all(|s| !s.is_missing()));
    }

    #[test]
    fn tree_cursor_casts() {
        use crate::default_impls::TreeCursor;
        use crate::{Cursor, TreeCursorStep};
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&tree_sitter_java::language()).unwrap();
        let text = b"class A { int a; int b; }";
        let tree = parser.parse(text, None).unwrap();
        let mut c = TreeCursor::new(text, tree.walk());
        let mut reference = tree.walk();

        fn first_child(c: &mut TreeCursor) -> bool {
            loop {
                match c.goto_first_child_internal() {
                    TreeCursorStep::Hidden => continue,
                    TreeCursorStep::Visible => return true,
                    TreeCursorStep::None => return false,
                }
            }
        }
        fn next_sibling(c: &mut TreeCursor) -> bool {
            match c.goto_next_sibling_internal() {
                TreeCursorStep::Hidden => {
                    first_child(c);
                    true
                }
                TreeCursorStep::Visible => true,
                TreeCursorStep::None => false,
            }
        }

        // pre-order traversal through the `*_internal` ffi, compared to the public cursor.
        let mut visited = 0;
        loop {
            assert_eq!(c.current_node().id(), reference.node().id());
            let node = reference.node();
            assert_eq!(
                c.parent_is_error(),
                node.parent().is_some_and(|p| p.is_error())
            );
            let st = c.current_status();
            assert_eq!(st.has_later_siblings, node.next_sibling().is_some());
            assert_eq!(
                st.has_later_named_siblings,
                node.next_named_sibling().is_some()
            );
            assert_eq!(
                st.field_id,
                reference.field_id().map_or(0, |x| x.get()),
                "{node:?}"
            );
            visited += 1;

            let (a, b) = (first_child(&mut c), reference.goto_first_child());
            assert_eq!(a, b);
            if b {
                continue;
            }
            loop {
                let (a, b) = (next_sibling(&mut c), reference.goto_next_sibling());
                assert_eq!(a, b);
                if b {
                    break;
                }
                let (a, b) = (c.goto_parent(), reference.goto_parent());
                assert_eq!(a, b);
                if !b {
                    assert!(visited > 10);
                    return;
                }
            }
        }
    }
}

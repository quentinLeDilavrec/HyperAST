use std::fmt::Display;
use std::ops::{Index, IndexMut};

use num::ToPrimitive;

use crate::Slice;
use crate::{Capture, utils::SafeUpcast};

// TODO use indexes on typed collections, it will for me to remove some casts and will help to normalize/generify indexes.
// it will also make it easier to maintain and change stuff later.
#[repr(transparent)]
#[derive(PartialEq, Eq, Clone, Copy)]
pub(crate) struct StateId(u32);

impl StateId {
    pub(crate) const MAX: Self = Self(u32::MAX);
    pub(crate) const ZERO: Self = Self(0);
    pub(crate) fn inc(&mut self) {
        self.0 += 1;
    }
}

/// Index of a step in [`Steps`].
#[repr(transparent)]
#[derive(PartialEq, Eq, Clone, Copy, PartialOrd, Debug, Hash)]
pub struct StepId(pub(crate) u16);

impl StepId {
    #[doc(hidden)]
    pub const NONE: Self = Self(u16::MAX);

    pub(crate) fn next_step_index(&self) -> StepId {
        Self(self.0 + 1)
    }
    pub(crate) fn prev_step_index(&self) -> StepId {
        Self(self.0.saturating_sub(1))
    }

    pub(crate) fn dec(&mut self) -> bool {
        if self.0 == 0 {
            false
        } else {
            self.0 -= 1;
            true
        }
    }

    pub(crate) fn inc(&mut self) {
        self.0 += 1;
    }

    pub const fn new(index: u16) -> Self {
        Self(index)
    }
}
impl std::ops::Add for StepId {
    type Output = Self;

    fn add(mut self, rhs: Self) -> Self::Output {
        self.0 += rhs.0;
        self
    }
}

impl std::ops::AddAssign for StepId {
    fn add_assign(&mut self, rhs: Self) {
        self.0 += rhs.0
    }
}

impl std::ops::SubAssign for StepId {
    fn sub_assign(&mut self, rhs: Self) {
        self.0 -= rhs.0
    }
}

impl std::fmt::Display for StepId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}

/// The steps of the compiled query automaton, indexed by [`StepId`].
///
/// See `QueryStep`, the element type. `Steps` wraps the plain `Vec` of steps
/// so that a different query compiler can hand them to `Query::from_parts`
/// as-is. Their `QueryStep` elements keep the raw layout a compiler would
/// produce.
#[derive(Clone, Debug)]
pub struct Steps(pub Vec<crate::step::QueryStep>);

impl Steps {
    pub(crate) fn contains(&self, step_index: StepId) -> bool {
        let step_index = step_index.0 as usize;
        step_index < self.0.len()
    }
    pub(crate) fn contains_slice(&self, slice: &Slice<StepId>) -> bool {
        // `slice` is a itself a bound, so we cannot trivially check inclusion.
        // Indeed, its end being equal to `self.0.len()` means elements of the slice are in the steps.
        self.contains(slice.offset) && (slice.offset.0 + slice.length.0) as usize <= self.0.len()
    }
    pub(crate) fn iter(&self) -> impl Iterator<Item = &crate::step::QueryStep> {
        self.0.iter()
    }

    pub(crate) fn set_immediate_pred(&mut self, s: StepId, i: u32) -> bool {
        self.0[s.0 as usize].set_immediate_pred(i)
    }

    pub(crate) fn extend(&mut self, steps: Steps) {
        let mut i = StepId::new(0);
        let mut j = StepId::new(num::cast(self.0.len()).unwrap());
        for s in steps.0 {
            let s = s.adapt(i, j);
            self.0.push(s);
            i.inc();
            j.inc();
        }
    }

    pub(crate) fn iter_mut(&mut self) -> impl Iterator<Item = &mut crate::step::QueryStep> {
        self.0.iter_mut()
    }

    pub(crate) fn count(&self) -> StepId {
        StepId(num::cast(self.0.len()).unwrap())
    }

    // pub(crate) fn set_neg(&mut self, sid: StepId) {
    //     self.0[sid.0 as usize].set_neg()
    // }
}

impl From<&crate::utils::Array<super::ffi_extra::TSQueryStep>> for Steps {
    fn from(value: &super::utils::Array<super::ffi_extra::TSQueryStep>) -> Self {
        Self(value.iter().map(|x| x.into()).collect())
    }
}

impl std::ops::Index<StepId> for Steps {
    type Output = crate::step::QueryStep;

    fn index(&self, index: StepId) -> &Self::Output {
        &self.0[index.0 as usize]
    }
}

#[repr(transparent)]
#[derive(PartialEq, Eq, Clone, Copy, PartialOrd, Debug, Hash)]
pub struct CaptureId(pub(crate) u16);

impl Default for CaptureId {
    fn default() -> Self {
        Self::ZERO // TODO check that
    }
}

impl From<u32> for CaptureId {
    fn from(value: u32) -> Self {
        CaptureId(
            value
                .to_u16()
                .unwrap_or_else(|| panic!("an u16 and not an u32 {value}")),
        )
    }
}

impl CaptureId {
    #[doc(hidden)]
    pub const NONE: Self = Self(u16::MAX);
    pub(crate) const ZERO: Self = Self(0);
    // const MAX: Self = Self(u16::MAX);
    pub(super) fn new(i: u32) -> Self {
        assert!(i <= u16::MAX as u32, "{}", i);
        Self(i as u16)
    }

    pub(crate) fn inc(&mut self) {
        self.0 += 1;
    }

    // fn index_from_usize(i: usize) -> Self {
    //     assert!(i < u16::MAX as usize);
    //     Self(i as u16)
    // }

    // fn zero() -> Self {
    //     Self(0)
    // }

    // fn one() -> Self {
    //     Self(1)
    // }
    pub fn to_usize(self) -> usize {
        self.0 as usize
    }
}

impl std::fmt::Display for CaptureId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "{}", self.0)
    }
}

#[repr(transparent)]
#[derive(PartialEq, Eq, Clone, Copy, Debug)]
pub(crate) struct CaptureListId(usize);

impl CaptureListId {
    pub(crate) const MAX: Self = Self(usize::MAX);
}

pub(crate) struct CaptureListPool<Node> {
    list: Vec<Option<Captures<Node>>>,
    // The maximum number of lists that we are allowed to allocate. We
    // never allow `list` to allocate more entries than this, dropping pending
    // matches if needed to stay under the limit.
    max_list_count: u32,
    // The number of lists allocated in `list` that are not currently in
    // use. We reuse those existing-but-unused lists before trying to
    // allocate any new ones. We use an invalid value (UINT32_MAX) for a
    // list's length to indicate that it's not in use.
    free_list_count: u32,
}

impl<Node> Default for CaptureListPool<Node> {
    fn default() -> Self {
        Self {
            list: Default::default(),
            max_list_count: u32::MAX,
            // max_list_count: 20,
            free_list_count: Default::default(),
        }
    }
}

#[repr(transparent)]
pub struct Captures<Node>(Vec<Capture<Node>>);
impl<Node> Captures<Node> {
    pub(crate) fn nodes_for_capture_index(&self, index: CaptureId) -> impl Iterator<Item = &Node> {
        self.0
            .iter()
            .filter(move |x| x.index == index)
            .map(|x| &x.node)
    }
    pub fn iter(&self) -> impl Iterator<Item = &Capture<Node>> {
        self.0.iter()
    }
    pub fn captures(&self) -> &[Capture<Node>] {
        &self.0
    }

    pub(crate) fn clear(&mut self) {
        self.0.clear()
    }

    pub(crate) fn push(&mut self, capture: Capture<Node>) {
        self.0.push(capture)
    }
}

impl<Node> std::ops::Deref for Captures<Node> {
    type Target = CaptureSlice<Node>;

    fn deref(&self) -> &Self::Target {
        let src: &[Capture<Node>] = self.0.as_slice();
        CaptureSlice::conv(src)
    }
}

impl<Node> std::borrow::Borrow<CaptureSlice<Node>> for Captures<Node> {
    fn borrow(&self) -> &CaptureSlice<Node> {
        let src: &[Capture<Node>] = self.0.as_slice();
        CaptureSlice::conv(src)
    }
}

impl<Node> Index<CaptureId> for Captures<Node> {
    type Output = Capture<Node>;

    fn index(&self, index: CaptureId) -> &Self::Output {
        let to: usize = index.0.to();
        &self.0[to]
    }
}

impl<'a, Node: Clone> IntoIterator for &'a Captures<Node> {
    type Item = &'a Capture<Node>;

    type IntoIter = std::slice::Iter<'a, Capture<Node>>;

    fn into_iter(self) -> Self::IntoIter {
        self.0.iter()
    }
}

#[derive(ref_cast::RefCastCustom)]
#[repr(transparent)]
pub struct CaptureSlice<Node>([Capture<Node>]);

impl<Node> CaptureSlice<Node> {
    #[ref_cast::ref_cast_custom]
    pub(crate) const fn conv(bytes: &[Capture<Node>]) -> &Self;

    const fn empty<'a>() -> &'a Self {
        CaptureSlice::conv(&[])
    }
    pub fn len(&self) -> usize {
        self.0.len()
    }
    pub(crate) fn contains(&self, i: CaptureId) -> bool {
        self.0.len() > i.0.to()
    }
}

impl<Node> Index<CaptureId> for CaptureSlice<Node> {
    type Output = Capture<Node>;

    fn index(&self, index: CaptureId) -> &Self::Output {
        let to: usize = index.0.to();
        &self.0[to]
    }
}

impl<Node: Clone> ToOwned for CaptureSlice<Node> {
    type Owned = Captures<Node>;

    fn to_owned(&self) -> Self::Owned {
        Captures(self.0.to_vec())
    }
}

impl<'a, Node: Clone> IntoIterator for &'a CaptureSlice<Node> {
    type Item = &'a Capture<Node>;

    type IntoIter = std::slice::Iter<'a, Capture<Node>>;

    fn into_iter(self) -> Self::IntoIter {
        self.0.iter()
    }
}

impl<Node> Index<CaptureListId> for CaptureListPool<Node> {
    type Output = Captures<Node>;

    fn index(&self, index: CaptureListId) -> &Self::Output {
        self.list[index.0.to_usize()].as_ref().unwrap()
    }
}

impl<Node> IndexMut<CaptureListId> for CaptureListPool<Node> {
    fn index_mut(&mut self, index: CaptureListId) -> &mut Self::Output {
        self.list[index.0].as_mut().unwrap()
    }
}
impl<Node> CaptureListPool<Node> {
    pub(super) fn release(&mut self, id: CaptureListId) {
        if id.0 >= self.list.len() {
            return;
        }
        // self.list[id.index_0].clear();
        self.list[id.0] = None;
        self.free_list_count += 1;
    }
    pub(super) fn get(&self, id: CaptureListId) -> &CaptureSlice<Node> {
        if id.0 >= self.list.len() {
            return CaptureSlice::empty();
        };
        self.list[id.0].as_ref().unwrap()
    }
    pub(super) fn pop(&mut self, id: CaptureListId) -> Captures<Node> {
        if id.0 >= self.list.len() {
            return Captures(vec![]);
        };
        let r = self.list[id.0].take();
        self.free_list_count += 1;
        r.unwrap()
    }
    pub(super) fn acquire(&mut self) -> CaptureListId {
        // First see if any already allocated list is currently unused.
        if self.free_list_count > 0 {
            for i in 0..self.list.len() {
                if self.list[i].is_none() {
                    self.list[i] = Some(Captures(vec![]));
                    self.free_list_count -= 1;
                    return CaptureListId(i);
                }
                // if self.list[i].len() == 0 {
                //     self.list[i].clear();
                //     self.free_list_count -= 1;
                //     return CaptureListId(i);
                // }
            }
        }

        // Otherwise allocate and initialize a new list, as long as that
        // doesn't put us over the requested maximum.
        let i = self.list.len();
        if i >= self.max_list_count as usize {
            return CaptureListId::MAX;
        }
        self.list.push(Some(Captures(vec![])));
        CaptureListId(i)
    }
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
pub struct PatternId(usize);

impl PatternId {
    pub(crate) const NONE: PatternId = PatternId(usize::MAX);
    pub const fn new(i: usize) -> Self {
        Self(i)
    }

    pub fn to_usize(self) -> usize {
        self.0
    }

    pub fn is_none(&self) -> bool {
        self == &Self::NONE
    }
}

impl Display for PatternId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}

/// One compiled pattern per [`PatternId`], indexed by it.
///
/// See `QueryPattern`, the element type. `Patterns` wraps the plain `Vec` of
/// patterns so that a different query compiler can hand them to
/// `Query::from_parts` as-is.
#[derive(Clone, Debug)]
pub struct Patterns(pub Vec<crate::pattern::QueryPattern>);
impl Patterns {
    pub(crate) fn len(&self) -> usize {
        self.0.len()
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = &crate::pattern::QueryPattern> {
        self.0.iter()
    }

    pub(crate) fn extend(&mut self, patterns: Patterns, offset: StepId, byte_offset: u32) {
        for p in patterns.0 {
            let p = p.adapt(offset, byte_offset);
            self.0.push(p);
        }
    }
}
impl Index<PatternId> for Patterns {
    type Output = crate::pattern::QueryPattern;

    fn index(&self, index: PatternId) -> &Self::Output {
        &self.0[index.0.to_usize()]
    }
}
impl IndexMut<PatternId> for Patterns {
    fn index_mut(&mut self, index: PatternId) -> &mut Self::Output {
        &mut self.0[index.0.to_usize()]
    }
}

impl From<&crate::utils::Array<crate::ffi_extra::QueryPattern>> for Patterns {
    fn from(val: &crate::utils::Array<crate::ffi_extra::QueryPattern>) -> Self {
        Patterns(val.iter().map(|x| x.into()).collect())
    }
}

/// Concatenated lists of negated field ids, indexed by a step's
/// `negated_field_list_id`. A zero-terminated run.
///
/// Wraps the plain `Vec` of field ids so that a different query compiler can
/// hand them to `Query::from_parts` as-is.
#[derive(Clone, Debug)]
pub struct NegatedFields(pub Vec<crate::ffi::TSFieldId>);
impl NegatedFields {
    pub(crate) fn get(
        &self,
        negated_field_list_id: u16,
    ) -> impl Iterator<Item = crate::ffi::TSFieldId> + '_ {
        self.0[negated_field_list_id as usize..]
            .iter()
            .take_while(|i| **i != 0)
            .copied()
    }

    /// Appends the incoming concatenated lists to `self` and returns the map
    /// translating each incoming list id to its id in the merged array:
    /// `map[old_id]` is where the list that started at `old_id` (in
    /// `negated_fields`) now starts.
    ///
    /// Lists that are already registered in `self` are reused instead of being
    /// appended, deduplicating like `ts_query__add_negated_fields` does within
    /// a single compilation.
    pub(crate) fn extend(&mut self, negated_fields: NegatedFields) -> Vec<u16> {
        let incoming = negated_fields.0;
        // The steps only ever reference list starts, so those are the only
        // map entries that need to be filled.
        let mut map = vec![0u16; incoming.len()];
        let mut i = 0;
        while i < incoming.len() {
            let start = i;
            while i < incoming.len() && incoming[i] != 0 {
                i += 1;
            }
            if i > start {
                map[start] = self.add_list(&incoming[start..i]);
            }
            i += 1; // skip the list's zero terminator
        }
        map
    }

    /// Registers the list `fields`, reusing the id of an identical existing
    /// list if there is one, and otherwise appending `fields` followed by its
    /// zero terminator and returning its start offset.
    ///
    /// Mirrors the deduplication of `ts_query__add_negated_fields`. `fields`
    /// must not be empty: the run at offset 0 is the empty sentinel list.
    fn add_list(&mut self, fields: &[crate::ffi::TSFieldId]) -> u16 {
        assert!(!fields.is_empty(), "a negated field list cannot be empty");
        let mut start = 0;
        while start < self.0.len() {
            let len = self.0[start..].iter().take_while(|f| **f != 0).count();
            if len == fields.len() && self.0[start..start + len] == fields[..] {
                return num::cast(start).unwrap();
            }
            start += len + 1; // skip the run and its terminator
        }
        let id = num::cast(self.0.len()).unwrap();
        self.0.extend_from_slice(fields);
        self.0.push(0);
        id
    }
}

impl From<&crate::utils::Array<crate::ffi::TSFieldId>> for NegatedFields {
    fn from(val: &crate::utils::Array<crate::ffi::TSFieldId>) -> Self {
        NegatedFields(val.iter().copied().collect())
    }
}

#[derive(Copy, Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct MappedPatternId(pub(crate) u16);
impl MappedPatternId {
    pub const fn new(i: u16) -> Self {
        Self(i)
    }

    pub(crate) fn inc(&mut self) {
        self.0 += 1;
    }

    pub fn to_usize(self) -> usize {
        self.0 as usize
    }

    pub(crate) fn present(&self) -> bool {
        self.0 != u16::MAX
    }

    pub(crate) fn disable(&mut self) {
        self.0 = u16::MAX;
    }

    pub(crate) fn dec(&mut self) {
        self.0 -= 1;
    }
}

impl std::ops::Add<usize> for MappedPatternId {
    type Output = MappedPatternId;

    fn add(self, rhs: usize) -> Self::Output {
        MappedPatternId(self.0 + rhs as u16)
    }
}

impl std::ops::Add for MappedPatternId {
    type Output = MappedPatternId;

    fn add(self, rhs: MappedPatternId) -> Self::Output {
        MappedPatternId(self.0 + rhs.0)
    }
}

impl std::ops::AddAssign for MappedPatternId {
    fn add_assign(&mut self, rhs: Self) {
        self.0 += rhs.0;
    }
}

/// Maps a root step to its pattern: one entry per *matching* root (not per
/// pattern), indexed by [`MappedPatternId`].
///
/// Ordered by root symbol: wildcard-rooted patterns first (stable), then the
/// others sorted by their root step's symbol (stable within equal symbols).
/// See `PatternEntry`, the element type. Wraps the plain `Vec` of entries so
/// that a different query compiler can hand them to `Query::from_parts`
/// as-is.
#[derive(Clone, Debug)]
pub struct PatternMap(pub Vec<crate::pattern::PatternEntry>);

impl PatternMap {
    pub(crate) fn new(one: crate::pattern::PatternEntry) -> Self {
        Self(vec![one])
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = &crate::pattern::PatternEntry> {
        self.0.iter()
    }

    pub(crate) fn len(&self) -> usize {
        self.0.len()
    }

    pub(crate) fn count(&self) -> MappedPatternId {
        MappedPatternId(self.0.len() as u16)
    }

    pub(crate) fn remove(&mut self, i: usize) -> crate::pattern::PatternEntry {
        self.0.remove(i)
    }

    pub(crate) fn iter_mut(&mut self) -> impl Iterator<Item = &mut crate::pattern::PatternEntry> {
        self.0.iter_mut()
    }

    pub(crate) fn enumerate(
        &self,
    ) -> impl Iterator<Item = (MappedPatternId, &crate::pattern::PatternEntry)> {
        self.0
            .iter()
            .enumerate()
            .map(|(i, x)| (MappedPatternId(i as u16), x))
    }

    pub(crate) fn into_enumerate(
        self,
    ) -> impl Iterator<Item = (MappedPatternId, crate::pattern::PatternEntry)> {
        self.0
            .into_iter()
            .enumerate()
            .map(|(i, x)| (MappedPatternId(i as u16), x))
    }

    pub(crate) fn after(
        &self,
        wildcard_root_pattern_count: MappedPatternId,
    ) -> impl Iterator<Item = &crate::pattern::PatternEntry> {
        self.0[wildcard_root_pattern_count.0 as usize..].iter()
    }

    pub(crate) fn insert(&mut self, i: MappedPatternId, p: crate::pattern::PatternEntry) {
        self.0.insert(i.0 as usize, p);
    }

    pub(crate) fn push(&mut self, p: crate::pattern::PatternEntry) {
        self.0.push(p);
    }

    /// Restores the ordering invariant relied upon by `Query::pattern_map_search`
    /// and `wildcard_root_pattern_count`: wildcard-rooted patterns first (stable),
    /// then the others sorted by their root step's symbol (stable within equal
    /// symbols). Only makes sense once the referenced steps are final.
    pub(crate) fn sort_by_root_symbol(&mut self, steps: &Steps) {
        self.0.sort_by_key(|e| {
            let s = steps[e.step_index].symbol;
            (if s == Symbol::WILDCARD_SYMBOL { 0 } else { 1 }, s.to_u16())
        });
    }

    pub(crate) fn get(&self, m: MappedPatternId) -> Option<&crate::pattern::PatternEntry> {
        self.0.get(m.0 as usize)
    }

    pub(crate) fn retain(&mut self, pattern_index: impl Fn(&crate::pattern::PatternEntry) -> bool) {
        self.0.retain(pattern_index);
    }
}

impl From<&crate::utils::Array<crate::ffi_extra::TSPatternEntry>> for PatternMap {
    fn from(val: &crate::utils::Array<crate::ffi_extra::TSPatternEntry>) -> Self {
        PatternMap(val.iter().map(|x| x.into()).collect())
    }
}

impl Index<MappedPatternId> for PatternMap {
    type Output = crate::pattern::PatternEntry;

    fn index(&self, index: MappedPatternId) -> &Self::Output {
        &self.0[index.0 as usize]
    }
}

/// One slot per [`PatternId`]; `DISABLED` means the pattern is disabled, the
/// other values are the position of the pattern in `PatternMap`.
#[derive(Clone, Debug)]
pub struct EnabledPatternMap {
    slots: Vec<MappedPatternId>,
    count: MappedPatternId,
}

impl EnabledPatternMap {
    pub(crate) const DISABLED: MappedPatternId = MappedPatternId(u16::MAX);

    /// One slot per pattern, the position of the pattern in `pattern_map`,
    /// `DISABLED` for the empty (predicate-only) ones.
    pub(crate) fn new(patterns: &Patterns, pattern_map: &PatternMap) -> Self {
        let mut slots = vec![];
        let mut count = MappedPatternId(0);
        for i in 0..patterns.len() {
            let i = PatternId::new(i);
            assert_ne!(patterns[i].steps.length, StepId::new(0));
            if patterns[i].is_empty() {
                slots.push(Self::DISABLED);
                continue;
            }
            slots.push(MappedPatternId(
                pattern_map
                    .iter()
                    .position(|x| x.pattern_index == i)
                    .expect("otherwise put u16::MAX?") as u16,
            ));
            count.inc();
        }
        Self { slots, count }
    }

    pub(crate) fn len(&self) -> usize {
        self.slots.len()
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = &MappedPatternId> {
        self.slots.iter()
    }

    /// Number of enabled patterns.
    pub(crate) fn count(&self) -> MappedPatternId {
        self.count
    }

    pub(crate) fn slots(&self) -> &[MappedPatternId] {
        &self.slots
    }

    /// Disables `pid` and shifts the position of the enabled patterns after it.
    /// Disabling an already disabled pattern is a no-op.
    pub(crate) fn disable(&mut self, pid: PatternId) {
        if !self.slots[pid.to_usize()].present() {
            return;
        }
        log::trace!("{:?}", self.slots);
        self.count.dec();
        let old = self.slots[pid.to_usize()];
        self.slots[pid.to_usize()].disable();
        for m in &mut self.slots {
            if m.present() && old < *m {
                assert_ne!(m.0, 0, "{:?}", pid);
                m.dec();
            }
        }
    }

    /// Disables every pattern but `pid`, which keeps the position `0`.
    pub(crate) fn set_only_one_enabled(&mut self, pid: PatternId) {
        self.slots[pid.to_usize()] = MappedPatternId(0);
        for (i, m) in self.slots.iter_mut().enumerate() {
            if i != pid.to_usize() {
                m.disable();
            }
        }
        self.count = MappedPatternId(1);
    }

    pub fn resolve(&self, index: usize) -> Option<MappedPatternId> {
        self.slots
            .iter()
            .position(|x| x.to_usize() == index)
            .map(|i| MappedPatternId(i as u16))
    }
}

impl Index<PatternId> for EnabledPatternMap {
    type Output = MappedPatternId;

    fn index(&self, index: PatternId) -> &Self::Output {
        &self.slots[index.to_usize()]
    }
}

#[derive(PartialEq, Eq, Clone, Copy, Hash, Debug)]
#[repr(transparent)]
pub struct Symbol(u16);

impl Symbol {
    pub const ERROR: Symbol = Symbol(u16::MAX);
    pub const _ERROR: Symbol = Symbol(u16::MAX - 1);
    pub const END: Symbol = Symbol(0);
    pub const WILDCARD_SYMBOL: Symbol = Symbol(0);

    pub fn to_usize(self) -> usize {
        self.0 as usize
    }

    pub fn is_error(&self) -> bool {
        self == &Self::ERROR || self == &Self::_ERROR
    }

    /// Wraps a raw grammar symbol id.
    pub const fn from_u16(symbol: u16) -> Self {
        Symbol(symbol)
    }

    pub const fn to_u16(self) -> u16 {
        self.0
    }

    pub(crate) fn from_ts_symbol(symbol: tree_sitter::ffi::TSSymbol) -> Self {
        Symbol(symbol)
    }

    pub(crate) fn symbol_name(self, query: &crate::Query) -> Option<&str> {
        crate::display::symbol_name(query, self.0)
    }
}

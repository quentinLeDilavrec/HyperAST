use std::fmt::Debug;

use super::TextPredicateCapture;

/// [`PerPattern`] Builder
pub struct PerPatternBuilder<P, Acc = Box<[P]>> {
    curr: Option<Vec<P>>,
    acc: Vec<Acc>,
}

impl<P, Acc> PerPatternBuilder<P, Acc> {
    pub fn with_patt_count(pat_count: usize) -> Self {
        Self {
            curr: None,
            acc: Vec::with_capacity(pat_count),
        }
    }
    pub fn push(&mut self, value: P) {
        self.curr.as_mut().unwrap().push(value)
    }

    #[allow(unused)] // TODO
    pub(crate) fn curr_len(&self) -> usize {
        self.curr.as_ref().unwrap().len()
    }
}

impl<P, Acc: From<Vec<P>>> PerPatternBuilder<P, Acc> {
    pub fn prep(&mut self) {
        if let Some(curr) = self.curr.take() {
            self.acc.push(curr.into());
        }
        self.curr = Some(vec![])
    }
    pub(crate) fn acc_build(mut self) -> Vec<Acc> {
        if let Some(curr) = self.curr.take() {
            self.acc.push(curr.into());
        }
        self.acc
    }
}

impl<P> PerPatternBuilder<P> {
    pub fn build(self) -> PerPattern<P> {
        PerPattern(self.acc_build().into())
    }
}

/// Efficiently packs/indexes elements P per PatternId
#[derive(Debug)]
pub struct PerPattern<P>(Box<[Box<[P]>]>);

pub type TextPredicateCaptures = PerPattern<TextPredicateCapture>;
pub type GeneralPredicates = PerPattern<QueryPredicate>;
pub type PropertyPredicates = PerPattern<(tree_sitter::QueryProperty, IsPositive)>;
pub type PropertySettings = PerPattern<tree_sitter::QueryProperty>;
type IsPositive = bool;

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum QueryPredicateArg {
    Capture(u32),
    String(Box<str>),
}
#[derive(Debug, PartialEq, Eq, Clone)]
pub struct QueryPredicate {
    pub operator: Box<str>,
    pub args: Box<[QueryPredicateArg]>,
}

impl<P: Debug> PerPattern<P> {
    pub(crate) fn empty() -> Self {
        PerPattern(Box::new([]))
    }

    pub fn preds_for_patern_id(&self, id: crate::indexed::PatternId) -> impl Iterator<Item = &P> {
        self.0[id.to_usize()].iter()
    }

    pub(crate) fn extend(&mut self, preds: PerPattern<P>) {
        let mut r = std::mem::take(&mut self.0).into_vec();
        r.extend(preds.0.into_vec());
        self.0 = r.into();
    }

    pub(crate) fn iter_mut(&mut self) -> impl Iterator<Item = std::slice::IterMut<'_, P>> + '_ {
        self.0.iter_mut().map(|x| x.iter_mut())
    }

    pub(crate) fn check_empty(&mut self) {
        self.0
            .iter_mut()
            .for_each(|x| assert!(x.is_empty(), "{:?}", x))
    }

    pub fn from_vec(preds: Vec<Vec<P>>) -> Self {
        PerPattern(
            preds
                .into_iter()
                .map(|x| x.into_boxed_slice())
                .collect::<Vec<_>>()
                .into_boxed_slice(),
        )
    }

    /// Number of patterns this container has an entry for.
    pub fn len(&self) -> usize {
        self.0.len()
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }
}

impl Clone for PerPattern<TextPredicateCapture> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl Clone for PerPattern<QueryPredicate> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl Clone for PerPattern<(tree_sitter::QueryProperty, IsPositive)> {
    fn clone(&self) -> Self {
        let inner = |x: &[_]| x.iter().map(|(x, b)| (qp_clone(x), *b)).collect();
        Self(self.0.iter().map(|x| inner(x)).collect())
    }
}

impl Clone for PerPattern<tree_sitter::QueryProperty> {
    fn clone(&self) -> Self {
        let inner = |x: &[_]| x.iter().map(qp_clone).collect();
        Self(self.0.iter().map(|x| inner(x)).collect())
    }
}

fn qp_clone(x: &tree_sitter::QueryProperty) -> tree_sitter::QueryProperty {
    tree_sitter::QueryProperty {
        key: x.key.clone(),
        value: x.value.clone(),
        capture_id: x.capture_id,
    }
}

impl Clone for PerPattern<ImmediateTextPredicate> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

/// A value-level text predicate, run immediately when the step it is attached
/// to is reached (`#EQ?`, `#NOT-EQ?`, `#MATCH?`, `#ANY?`).
///
/// `matches` typically holds the literal string or regex; the comparison with
/// the node's text is done by [`crate::Query`] at match time. Exposed as part
/// of the `ImmediatePredicates` public surface.
///
/// `PartialEq` compares [`Self::MatchString`] by the compiled regex pattern
/// string, so it is meaningful to deduplicate/compare predicates built from
/// different sources.
#[derive(Debug, Clone)]
#[allow(clippy::enum_variant_names)]
pub enum ImmediateTextPredicate<T = Box<str>> {
    /// `#EQ?`/`#NOT-EQ?`: the capture's text must (not) equal `str`.
    EqString { str: T, is_positive: bool },
    /// `#MATCH?`: the capture's text must match the regex `re`.
    MatchString { re: regex::bytes::Regex },
    /// `#ANY?` (TODO): the capture's text must be one of the given strings.
    #[allow(dead_code)] // TODO
    AnyString(Box<[T]>),
}

impl PartialEq for ImmediateTextPredicate {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (
                Self::EqString {
                    str: l_str,
                    is_positive: l_is_positive,
                },
                Self::EqString {
                    str: r_str,
                    is_positive: r_is_positive,
                },
            ) => l_str == r_str && l_is_positive == r_is_positive,
            (Self::MatchString { re: l_re }, Self::MatchString { re: r_re }) => {
                l_re.as_str() == r_re.as_str()
            }
            (Self::AnyString(l0), Self::AnyString(r0)) => l0 == r0,
            _ => false,
        }
    }
}

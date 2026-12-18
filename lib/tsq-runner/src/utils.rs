/// Mirror of tree-sitter's `Array(T)` macro (`lib/src/array.h`):
/// ```c
/// struct { T *contents; uint32_t size; uint32_t capacity; }
/// ```
///
/// NOTE: `contents` is NULL while the array is empty, so never feed it directly
/// to `slice::from_raw_parts`, go through [`Array::as_slice`].
#[repr(C)]
#[derive(Debug)]
pub(crate) struct Array<T> {
    pub(crate) contents: *mut T,
    pub(crate) size: u32,
    pub(crate) capacity: u32,
}

impl<T> Array<T> {
    pub(crate) fn len(&self) -> usize {
        self.size as usize
    }

    pub(crate) fn as_slice(&self) -> &[T] {
        if self.contents.is_null() {
            // an empty tree-sitter array has no allocation
            debug_assert_eq!(self.size, 0);
            return &[];
        }
        debug_assert!(self.size <= self.capacity);
        // SAFETY: the array is owned by a live `TSQuery` and `contents` points to
        // `size` initialized elements.
        unsafe { std::slice::from_raw_parts(self.contents, self.size as usize) }
    }

    #[allow(unused)] // TODO
    pub(crate) fn search_sorted_by<C: Ord, F: Fn(&T) -> C>(
        &self,
        f: F,
        needle: C,
    ) -> Option<usize> {
        self.as_slice().binary_search_by_key(&needle, f).ok()
    }
}

impl<T> Array<T> {
    pub(crate) fn iter(&self) -> impl Iterator<Item = &T> + '_ {
        self.as_slice().iter()
    }
}

impl<T, I: std::slice::SliceIndex<[T]>> std::ops::Index<I> for Array<T> {
    type Output = I::Output;

    fn index(&self, index: I) -> &Self::Output {
        std::ops::Index::index(self.as_slice(), index)
    }
}

impl<T> std::ops::IndexMut<usize> for Array<T> {
    fn index_mut(&mut self, index: usize) -> &mut Self::Output {
        assert!(index < self.size as usize);
        // SAFETY: bounds checked above, `contents` is non-null since `size > 0`
        unsafe { &mut *self.contents.add(index) }
    }
}

/// Mirror of tree-sitter's `SymbolTable` (`lib/src/query.c`).
#[repr(C)]
pub(super) struct SymbolTable {
    pub(super) characters: Array<std::ffi::c_char>,
    pub(super) slices: Array<Slice>,
}

/// Mirror of tree-sitter's `Slice` (`lib/src/query.c`).
#[repr(C)]
#[derive(Debug)]
pub(super) struct Slice {
    pub(super) offset: u32,
    pub(super) length: u32,
}

#[allow(dead_code)] // TODO
impl SymbolTable {
    pub(super) fn len(&self) -> usize {
        self.slices.len()
    }

    pub(super) fn symbol_table_name_for_id(&self, id: u16) -> &[std::ffi::c_char] {
        let slice = &self.slices[id as usize];
        let o0 = slice.offset;
        let o1 = o0 + slice.length;
        &self.characters[o0 as usize..o1 as usize]
    }
}

pub(crate) trait SafeUpcast<T>: Copy {
    fn to(self) -> T;
    fn to_usize(self) -> usize;
}

impl SafeUpcast<usize> for usize {
    fn to(self) -> usize {
        self
    }
    fn to_usize(self) -> usize {
        self
    }
}

impl SafeUpcast<usize> for u32 {
    fn to(self) -> usize {
        self as usize
    }
    fn to_usize(self) -> usize {
        self as usize
    }
}

impl SafeUpcast<usize> for u16 {
    fn to(self) -> usize {
        self as usize
    }
    fn to_usize(self) -> usize {
        self as usize
    }
}

impl SafeUpcast<u32> for u16 {
    fn to(self) -> u32 {
        self as u32
    }
    fn to_usize(self) -> usize {
        self as usize
    }
}

#[allow(clippy::len_without_is_empty)] // public trait; adding `is_empty` would be an API change
pub trait ArrayStr {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_>;
    fn len(&self) -> usize;
}

impl ArrayStr for &dyn ArrayStr {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        (*self).iter()
    }

    fn len(&self) -> usize {
        (*self).len()
    }
}

impl ArrayStr for [String] {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(self.iter().map(|x| x.as_str()))
    }

    fn len(&self) -> usize {
        (*self).len()
    }
}

impl ArrayStr for [&str] {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(self.iter().copied())
    }

    fn len(&self) -> usize {
        (*self).len()
    }
}

impl ArrayStr for &[&str] {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new((*self).iter().copied())
    }

    fn len(&self) -> usize {
        (*self).len()
    }
}

impl ArrayStr for std::sync::Arc<[String]> {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        use std::ops::Deref;
        Box::new(self.deref().iter().map(|x| x.as_str()))
    }

    fn len(&self) -> usize {
        use std::ops::Deref;
        self.deref().len()
    }
}

impl ArrayStr for std::sync::Arc<[&str]> {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        use std::ops::Deref;
        Box::new(self.deref().iter().copied())
    }

    fn len(&self) -> usize {
        use std::ops::Deref;
        self.deref().len()
    }
}

impl ArrayStr for std::slice::Iter<'_, &str>
where
    Self: Clone,
{
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(self.clone().copied())
    }

    fn len(&self) -> usize {
        <std::slice::Iter<'_, _> as ExactSizeIterator>::len(self)
    }
}

impl ArrayStr for std::slice::Iter<'_, String>
where
    Self: Clone,
{
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(self.clone().map(|s| s.as_str()))
    }

    fn len(&self) -> usize {
        <std::slice::Iter<'_, _> as ExactSizeIterator>::len(self)
    }
}

impl ArrayStr for Vec<String> {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(<[String]>::iter(self).map(|s| s.as_str()))
    }

    fn len(&self) -> usize {
        std::vec::Vec::<_>::len(self)
    }
}

impl ArrayStr for Vec<&str> {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(<[&str]>::iter(self).copied())
    }

    fn len(&self) -> usize {
        std::vec::Vec::<_>::len(self)
    }
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct ZeroSepArrayStr {
    len: usize,
    s: std::sync::Arc<str>,
}

impl From<&[&str]> for ZeroSepArrayStr {
    fn from(arr: &[&str]) -> Self {
        arr.iter().collect()
    }
}

impl<T: AsRef<str>> FromIterator<T> for ZeroSepArrayStr {
    fn from_iter<U: IntoIterator<Item = T>>(iter: U) -> Self {
        let mut len = 0;
        let mut s = String::default();
        for x in iter {
            if !s.is_empty() {
                s.push('\0');
            }
            let x = x.as_ref();
            len = len + 1 + x.chars().filter(|x| *x == '\0').count();
            s.push_str(x);
        }
        let s = s.into();
        Self { len, s }
    }
}

impl ArrayStr for ZeroSepArrayStr {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        use std::ops::Deref;
        Box::new(self.s.deref().split('\0'))
    }

    fn len(&self) -> usize {
        self.len
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug, Hash)]
pub struct ZeroSepArrayStrStatic {
    len: usize,
    s: &'static str,
}

impl From<&[&str]> for ZeroSepArrayStrStatic {
    fn from(arr: &[&str]) -> Self {
        arr.iter().collect()
    }
}

impl<T: AsRef<str>> FromIterator<T> for ZeroSepArrayStrStatic {
    fn from_iter<U: IntoIterator<Item = T>>(iter: U) -> Self {
        let mut len = 0;
        let mut s = String::default();
        for x in iter {
            if !s.is_empty() {
                s.push('\0');
            }
            let x = x.as_ref();
            len = len + 1 + x.chars().filter(|x| *x == '\0').count();
            s.push_str(x);
        }
        let s: Box<str> = s.into();
        let s = Box::leak(s);
        log::debug!("making a str static to build a ZeroSepArrayStrStatic");
        Self { len, s }
    }
}

impl ArrayStr for ZeroSepArrayStrStatic {
    fn iter(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(self.s.split('\0'))
    }

    fn len(&self) -> usize {
        self.len
    }
}

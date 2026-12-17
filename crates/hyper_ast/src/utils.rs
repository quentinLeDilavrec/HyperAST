use core::fmt;
use std::hash::{BuildHasher, Hash, Hasher};
use std::str::FromStr;

pub fn hash<T: ?Sized + Hash>(x: &T) -> u64 {
    static H: std::sync::LazyLock<crate::compat::DefaultHashBuilder> =
        std::sync::LazyLock::new(|| crate::compat::DefaultHashBuilder::default());
    H.hash_one(x)
}

/// Creates the `u64` hash value for the given value using the given hash builder.
pub fn make_hash<T>(builder: &impl BuildHasher, value: &T) -> u64
where
    T: ?Sized + Hash,
{
    let state = &mut builder.build_hasher();
    value.hash(state);
    state.finish()
}

pub fn clamp_u64_to_u32(x: &u64) -> u32 {
    (((x & 0xffff0000) >> 32) as u32) ^ ((x & 0xffff) as u32)
}

#[derive(Clone)]
pub struct MemoryUsage {
    allocated: Bytes,
}

impl fmt::Display for MemoryUsage {
    fn fmt(&self, fmt: &mut fmt::Formatter) -> fmt::Result {
        self.allocated.fmt(fmt)
    }
}

impl From<MemoryUsage> for Bytes {
    fn from(val: MemoryUsage) -> Self {
        val.allocated
    }
}

impl From<MemoryUsage> for isize {
    fn from(val: MemoryUsage) -> Self {
        val.allocated.bytes()
    }
}

impl From<&MemoryUsage> for isize {
    fn from(val: &MemoryUsage) -> Self {
        val.allocated.bytes()
    }
}

impl std::ops::Sub for MemoryUsage {
    type Output = MemoryUsage;
    fn sub(self, rhs: MemoryUsage) -> MemoryUsage {
        MemoryUsage {
            allocated: self.allocated - rhs.allocated,
        }
    }
}

impl std::ops::Add for MemoryUsage {
    type Output = MemoryUsage;
    fn add(self, rhs: MemoryUsage) -> MemoryUsage {
        MemoryUsage {
            allocated: self.allocated + rhs.allocated,
        }
    }
}
#[cfg(all(target_os = "windows"))]
pub fn memusage() -> MemoryUsage {
    MemoryUsage {
        allocated: Bytes(-1),
    }
}

#[cfg(all(target_os = "linux", target_env = "gnu", not(feature = "jemalloc")))]
pub fn memusage() -> MemoryUsage {
    memusage_linux()
}
#[cfg(all(target_os = "linux", target_env = "gnu", feature = "jemalloc"))]
pub fn memusage() -> MemoryUsage {
    memusage_linux()
}
#[cfg(all(target_os = "macos", feature = "jemalloc"))]
pub fn memusage() -> MemoryUsage {
    memusage_linux()
}

#[cfg(all(target_os = "linux", target_env = "gnu", not(feature = "jemalloc")))]
pub fn memusage_linux() -> MemoryUsage {
    // todo!()
    // // Linux/glibc has 2 APIs for allocator introspection that we can use: mallinfo and mallinfo2.
    // // mallinfo uses `int` fields and cannot handle memory usage exceeding 2 GB.
    // // mallinfo2 is very recent, so its presence needs to be detected at runtime.
    // // Both are abysmally slow.

    // use std::ffi::CStr;
    // use std::sync::atomic::{AtomicUsize, Ordering};

    // static MALLINFO2: AtomicUsize = AtomicUsize::new(1);

    // let mut mallinfo2 = MALLINFO2.load(Ordering::Relaxed);
    // if mallinfo2 == 1 {
    //     let cstr = CStr::from_bytes_with_nul(b"mallinfo2\0").unwrap();
    //     mallinfo2 = unsafe { libc::dlsym(libc::RTLD_DEFAULT, cstr.as_ptr()) } as usize;
    //     // NB: races don't matter here, since they'll always store the same value
    //     MALLINFO2.store(mallinfo2, Ordering::Relaxed);
    // }

    // if mallinfo2 == 0 {
    //     // mallinfo2 does not exist, use mallinfo.
    //     let alloc = unsafe { libc::mallinfo() }.uordblks as isize;
    //     MemoryUsage {
    //         allocated: Bytes(alloc),
    //     }
    // } else {
    //     let mallinfo2: fn() -> libc::mallinfo2 = unsafe { std::mem::transmute(mallinfo2) };
    //     let alloc = mallinfo2().uordblks as isize;
    //     MemoryUsage {
    //         allocated: Bytes(alloc),
    //     }
    // }
    log::debug!("no way of measuring heap precisely");
    let allocated = 0;
    MemoryUsage {
        allocated: Bytes(allocated as isize),
    }
}

#[cfg(all(target_os = "linux", target_env = "gnu", feature = "jemalloc"))]
pub fn memusage_linux() -> MemoryUsage {
    // #[cfg(not(target_env = "msvc"))]
    use jemalloc_ctl::{epoch, stats};
    // Obtain a MIB for the `epoch`, `stats.allocated`, and
    // `atats.resident` keys:
    let e = epoch::mib().unwrap();
    let allocated = stats::allocated::mib().unwrap();
    // let resident = stats::resident::mib().unwrap();
    e.advance().unwrap();

    // Read statistics using MIB key:
    let allocated = allocated.read().unwrap();
    // let allocated = 0;
    // let resident = resident.read().unwrap();
    // println!("{} bytes allocated/{} bytes resident", allocated, resident);
    MemoryUsage {
        allocated: Bytes(allocated as isize),
    }
}

#[cfg(all(target_os = "macos", feature = "jemalloc"))]
pub fn memusage_linux() -> MemoryUsage {
    // #[cfg(not(target_env = "msvc"))]
    use jemalloc_ctl::{epoch, stats};
    // Obtain a MIB for the `epoch`, `stats.allocated`, and
    // `atats.resident` keys:
    let e = epoch::mib().unwrap();
    let allocated = stats::allocated::mib().unwrap();
    // let resident = stats::resident::mib().unwrap();
    e.advance().unwrap();

    // Read statistics using MIB key:
    let allocated = allocated.read().unwrap();
    // let allocated = 0;
    // let resident = resident.read().unwrap();
    // println!("{} bytes allocated/{} bytes resident", allocated, resident);
    MemoryUsage {
        allocated: Bytes(allocated as isize),
    }
}

#[derive(Default, PartialEq, Eq, PartialOrd, Ord, Hash, Clone, Copy)]
pub struct Bytes(isize);

impl Bytes {
    pub fn megabytes(self) -> isize {
        self.0 / 1024 / 1024
    }
    pub fn bytes(self) -> isize {
        self.0
    }
}

impl fmt::Display for Bytes {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let bytes = self.0;
        let mut value = bytes;
        let mut suffix = "b";
        if value.abs() > 4096 {
            value /= 1024;
            suffix = "kb";
            if value.abs() > 4096 {
                value /= 1024;
                suffix = "mb";
            }
        }
        f.pad(&format!("{}{}", value, suffix))
    }
}

impl From<&Bytes> for isize {
    fn from(val: &Bytes) -> Self {
        val.0
    }
}

impl std::ops::AddAssign<usize> for Bytes {
    fn add_assign(&mut self, x: usize) {
        self.0 += x as isize;
    }
}

impl std::ops::AddAssign<Bytes> for Bytes {
    fn add_assign(&mut self, x: Bytes) {
        self.0 += x.0;
    }
}

impl std::ops::Sub for Bytes {
    type Output = Bytes;
    fn sub(self, rhs: Bytes) -> Bytes {
        Bytes(self.0 - rhs.0)
    }
}

impl std::ops::Add for Bytes {
    type Output = Bytes;
    fn add(self, rhs: Bytes) -> Bytes {
        Bytes(self.0 + rhs.0)
    }
}

#[derive(Clone)]
pub struct Url {
    pub protocol: String,
    pub domain: String,
    pub path: String,
}

impl TryFrom<&str> for Url {
    type Error = ();

    fn try_from(value: &str) -> Result<Self, Self::Error> {
        Url::from_str(value)
    }
}

impl TryFrom<String> for Url {
    type Error = ();

    fn try_from(value: String) -> Result<Self, Self::Error> {
        Url::from_str(&value)
    }
}

impl FromStr for Url {
    type Err = ();

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let (protocol, rest) = match s.split_once("://") {
            Some((protocol, rest)) => (protocol, rest),
            None => ("https", s),
        };

        let (domain, path) = rest.split_once("/").ok_or(())?;

        Ok(Self {
            protocol: protocol.to_string(),
            domain: domain.to_string(),
            path: path.to_string(),
        })
    }
}

impl std::fmt::Display for Url {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}://{}/{}", self.protocol, self.domain, self.path)
    }
}

pub(crate) struct ComposedIter<A, B>(Option<A>, Option<B>);
impl<A, B> ComposedIter<A, B> {
    pub fn new(a: A, b: B) -> Self {
        ComposedIter(Some(a), Some(b))
    }
}
impl<A: Iterator, B: Iterator<Item = A::Item>> Iterator for ComposedIter<A, B> {
    type Item = A::Item;
    fn next(&mut self) -> Option<Self::Item> {
        and_then_or_clear(&mut self.0, Iterator::next).or_else(|| self.1.as_mut()?.next())
    }
    fn size_hint(&self) -> (usize, Option<usize>) {
        let x = self.0.as_ref().map_or((0, Some(0)), Iterator::size_hint);
        let y = self.1.as_ref().map_or((0, Some(0)), Iterator::size_hint);
        (x.0 + y.0, Some(x.1.unwrap() + y.1.unwrap()))
    }
}
impl<A: DoubleEndedIterator, B: DoubleEndedIterator<Item = A::Item>> DoubleEndedIterator
    for ComposedIter<A, B>
{
    fn next_back(&mut self) -> Option<Self::Item> {
        and_then_or_clear(&mut self.1, DoubleEndedIterator::next_back)
            .or_else(|| self.0.as_mut()?.next_back())
    }
}
impl<A: ExactSizeIterator, B: ExactSizeIterator<Item = A::Item>> ExactSizeIterator
    for ComposedIter<A, B>
{
}

fn and_then_or_clear<T, U>(opt: &mut Option<T>, f: impl FnOnce(&mut T) -> Option<U>) -> Option<U> {
    let x = f(opt.as_mut()?);
    if x.is_none() {
        *opt = None;
    }
    x
}

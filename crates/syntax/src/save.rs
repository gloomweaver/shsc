//! Writes the compiler's tables to bytes and reads them back, for results that are kept
//! between runs. The form is that of memory, so only the very same compiler can read it;
//! whoever keeps such bytes has to make sure of that, and that they are intact.
use crate::intern::{FxMap, FxSet, Sym};
use crate::span::{Diag, Span};
use std::hash::Hash;
use std::path::PathBuf;

#[derive(Default)]
pub struct Out {
    pub bytes: Vec<u8>,
}
pub struct In<'a> {
    bytes: &'a [u8],
}

impl Out {
    fn raw<T>(&mut self, v: &[T]) {
        let n = std::mem::size_of_val(v);
        self.bytes.reserve(n);
        // SAFETY: there is room for `n` bytes, and any memory may be copied as bytes.
        unsafe {
            std::ptr::copy_nonoverlapping(v.as_ptr() as *const u8, self.bytes.as_mut_ptr().add(self.bytes.len()), n);
            self.bytes.set_len(self.bytes.len() + n);
        }
    }
}
impl<'a> In<'a> {
    pub fn new(bytes: &'a [u8]) -> In<'a> {
        In { bytes }
    }
    pub fn take(&mut self, n: usize) -> &'a [u8] {
        let (a, b) = self.bytes.split_at(n);
        self.bytes = b;
        a
    }
    /// # Safety
    /// The next bytes must have been `n` values of this type.
    unsafe fn raw<T>(&mut self, n: usize) -> Vec<T> {
        let b = self.take(n * std::mem::size_of::<T>());
        let mut v = Vec::with_capacity(n);
        std::ptr::copy_nonoverlapping(b.as_ptr(), v.as_mut_ptr() as *mut u8, b.len());
        v.set_len(n);
        v
    }
}

pub trait Save: Sized {
    fn put(&self, o: &mut Out);
    fn get(i: &mut In) -> Self;
    fn put_all(v: &[Self], o: &mut Out) {
        v.iter().for_each(|x| x.put(o));
    }
    fn get_all(n: usize, i: &mut In) -> Vec<Self> {
        (0..n).map(|_| Self::get(i)).collect()
    }
}

/// Copies values of a type as they are.
/// # Safety
/// `T` must hold no pointers.
pub unsafe fn put_plain<T: Copy>(v: &[T], o: &mut Out) {
    o.raw(v);
}
/// # Safety
/// The bytes must come from `put_plain` of the same type.
pub unsafe fn get_plain<T: Copy>(n: usize, i: &mut In) -> Vec<T> {
    i.raw(n)
}

/// For types without pointers, which are copied as they are. Only list types here that
/// are made of numbers, flags and other such types.
#[macro_export]
macro_rules! save_plain {
    ($($t:ty),* $(,)?) => {$(
        impl $crate::save::Save for $t {
            fn put(&self, o: &mut $crate::save::Out) {
                unsafe { $crate::save::put_plain(std::slice::from_ref(self), o) }
            }
            fn get(i: &mut $crate::save::In) -> Self {
                unsafe { $crate::save::get_plain::<$t>(1, i)[0] }
            }
            fn put_all(v: &[Self], o: &mut $crate::save::Out) {
                unsafe { $crate::save::put_plain(v, o) }
            }
            fn get_all(n: usize, i: &mut $crate::save::In) -> Vec<Self> {
                unsafe { $crate::save::get_plain(n, i) }
            }
        }
    )*};
}
/// For structs, field by field. A field that is left out here does not compile.
#[macro_export]
macro_rules! save_struct {
    ($($t:ident { $($f:ident),* $(,)? })*) => {$(
        impl $crate::save::Save for $t {
            fn put(&self, o: &mut $crate::save::Out) {
                let $t { $($f),* } = self;
                $($crate::save::Save::put($f, o);)*
            }
            fn get(i: &mut $crate::save::In) -> Self {
                $(let $f = $crate::save::Save::get(i);)*
                $t { $($f),* }
            }
        }
    )*};
}
/// For enums: each variant with a number of its own and names for its parts.
#[macro_export]
macro_rules! save_enum {
    ($t:ident { $($n:literal $v:ident $(($($f:ident),*))?),* $(,)? }) => {
        impl $crate::save::Save for $t {
            fn put(&self, o: &mut $crate::save::Out) {
                match self {
                    $($t::$v $(($($f),*))? => {
                        o.bytes.push($n);
                        $($($crate::save::Save::put($f, o);)*)?
                    })*
                }
            }
            fn get(i: &mut $crate::save::In) -> Self {
                match i.take(1)[0] {
                    $($n => {
                        $($(let $f = $crate::save::Save::get(i);)*)?
                        $t::$v $(($($f),*))?
                    })*
                    n => panic!("variant {n} in saved data"),
                }
            }
        }
    };
}

save_plain!(u8, u32, u64, u128, usize, bool, Sym, Span, crate::lexer::Tok);
save_struct! { Diag { span, msg } }

impl<T: Save> Save for Vec<T> {
    fn put(&self, o: &mut Out) {
        self.len().put(o);
        T::put_all(self, o);
    }
    fn get(i: &mut In) -> Self {
        let n = usize::get(i);
        T::get_all(n, i)
    }
}
impl<T: Save> Save for Box<[T]> {
    fn put(&self, o: &mut Out) {
        self.len().put(o);
        T::put_all(self, o);
    }
    fn get(i: &mut In) -> Self {
        Vec::get(i).into()
    }
}
impl<T: Save> Save for Box<T> {
    fn put(&self, o: &mut Out) {
        (**self).put(o);
    }
    fn get(i: &mut In) -> Self {
        Box::new(T::get(i))
    }
}
impl Save for String {
    fn put(&self, o: &mut Out) {
        self.len().put(o);
        o.bytes.extend_from_slice(self.as_bytes());
    }
    fn get(i: &mut In) -> Self {
        let n = usize::get(i);
        String::from_utf8(i.take(n).to_vec()).expect("text in saved data")
    }
}
impl Save for PathBuf {
    fn put(&self, o: &mut Out) {
        use std::os::unix::ffi::OsStrExt;
        self.as_os_str().as_bytes().to_vec().put(o);
    }
    fn get(i: &mut In) -> Self {
        use std::os::unix::ffi::OsStringExt;
        std::ffi::OsString::from_vec(Vec::get(i)).into()
    }
}
impl<T: Save> Save for Option<T> {
    fn put(&self, o: &mut Out) {
        self.is_some().put(o);
        self.iter().for_each(|x| x.put(o));
    }
    fn get(i: &mut In) -> Self {
        bool::get(i).then(|| T::get(i))
    }
}
impl<A: Save, B: Save> Save for (A, B) {
    fn put(&self, o: &mut Out) {
        self.0.put(o);
        self.1.put(o);
    }
    fn get(i: &mut In) -> Self {
        (A::get(i), B::get(i))
    }
}
impl<A: Save, B: Save, C: Save> Save for (A, B, C) {
    fn put(&self, o: &mut Out) {
        self.0.put(o);
        self.1.put(o);
        self.2.put(o);
    }
    fn get(i: &mut In) -> Self {
        (A::get(i), B::get(i), C::get(i))
    }
}
impl<K: Save + Eq + Hash, V: Save> Save for FxMap<K, V> {
    fn put(&self, o: &mut Out) {
        self.len().put(o);
        for (k, v) in self {
            k.put(o);
            v.put(o);
        }
    }
    fn get(i: &mut In) -> Self {
        let n = usize::get(i);
        let mut m = FxMap::with_capacity_and_hasher(n, Default::default());
        m.extend((0..n).map(|_| (K::get(i), V::get(i))));
        m
    }
}
impl<K: Save + Eq + Hash> Save for FxSet<K> {
    fn put(&self, o: &mut Out) {
        self.len().put(o);
        self.iter().for_each(|k| k.put(o));
    }
    fn get(i: &mut In) -> Self {
        let n = usize::get(i);
        let mut m = FxSet::with_capacity_and_hasher(n, Default::default());
        m.extend((0..n).map(|_| K::get(i)));
        m
    }
}

/// Tells damaged bytes from intact ones; it does not protect from anybody.
pub fn checksum(b: &[u8]) -> u64 {
    const K: u64 = 0x9e37_79b9_7f4a_7c15;
    let mut s = [1u64, 2, 3, 4];
    let mut chunks = b.chunks_exact(32);
    for c in &mut chunks {
        for (s, w) in s.iter_mut().zip(c.chunks_exact(8)) {
            *s = (*s ^ u64::from_le_bytes(w.try_into().unwrap())).wrapping_mul(K).rotate_left(29);
        }
    }
    let mut r = b.len() as u64;
    for w in chunks.remainder() {
        r = (r ^ *w as u64).wrapping_mul(K).rotate_left(29);
    }
    s.iter().fold(r, |r, s| (r ^ s).wrapping_mul(K) ^ (r >> 31))
}

#[test]
fn comes_back_the_same() {
    type T = (Vec<(u32, String)>, Option<Box<[u32]>>, FxMap<u32, Vec<bool>>);
    let v: T = (vec![(1, "a\u{e9}".into()), (2, String::new())], Some(vec![7, 8].into()), [(3, vec![true]), (4, vec![])].into_iter().collect());
    let mut o = Out::default();
    v.put(&mut o);
    assert_eq!(T::get(&mut In::new(&o.bytes)), v);
    let mut c = o.bytes.clone();
    for i in 0..c.len() {
        c[i] ^= 1;
        assert_ne!(checksum(&c), checksum(&o.bytes));
        c[i] ^= 1;
    }
}

//! String interner. A `Sym` is an index, so names compare and hash as a `u32`.
use std::collections::HashMap;
use std::hash::{BuildHasherDefault, Hasher};

/// Multiply-xor hasher: fast on the short keys and integer ids used everywhere.
#[derive(Default, Clone, Copy)]
pub struct FxHasher(u64);

const K: u64 = 0x517c_c1b7_2722_0a95;

impl FxHasher {
    #[inline]
    fn add(&mut self, w: u64) {
        self.0 = (self.0.rotate_left(5) ^ w).wrapping_mul(K);
    }
}

impl Hasher for FxHasher {
    fn write(&mut self, bytes: &[u8]) {
        let mut chunks = bytes.chunks_exact(8);
        for c in &mut chunks {
            self.add(u64::from_le_bytes(c.try_into().unwrap()));
        }
        let mut last = 0u64;
        for (i, b) in chunks.remainder().iter().enumerate() {
            last |= (*b as u64) << (i * 8);
        }
        self.add(last ^ ((bytes.len() as u64) << 56));
    }
    fn write_u8(&mut self, n: u8) {
        self.add(n as u64)
    }
    fn write_u32(&mut self, n: u32) {
        self.add(n as u64)
    }
    fn write_u64(&mut self, n: u64) {
        self.add(n)
    }
    fn write_usize(&mut self, n: usize) {
        self.add(n as u64)
    }
    fn finish(&self) -> u64 {
        // hashbrown takes its control bits from the top, so mix them down too.
        self.0 ^ (self.0 >> 32)
    }
}

pub type FxMap<K, V> = HashMap<K, V, BuildHasherDefault<FxHasher>>;
pub type FxSet<K> = std::collections::HashSet<K, BuildHasherDefault<FxHasher>>;

#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Debug, Default)]
pub struct Sym(pub u32);

pub struct Interner {
    map: FxMap<&'static str, Sym>,
    strs: Vec<&'static str>,
    /// Names from before, which other interners share.
    base: Option<std::sync::Arc<Interner>>,
    /// How many these are.
    from: u32,
}

impl Default for Interner {
    fn default() -> Self {
        Interner::new()
    }
}

impl Interner {
    pub fn new() -> Interner {
        let mut i = Interner { map: FxMap::default(), strs: Vec::new(), base: None, from: 0 };
        i.intern("");
        i
    }
    /// Has all names of `base`, and room for more.
    pub fn over(base: std::sync::Arc<Interner>) -> Interner {
        let from = base.from + base.strs.len() as u32;
        Interner { map: FxMap::default(), strs: Vec::new(), base: Some(base), from }
    }
    /// Names live as long as the compiler process, so the text is leaked once.
    pub fn intern(&mut self, s: &str) -> Sym {
        if let Some(y) = self.known(s) {
            return y;
        }
        let y = Sym(self.from + self.strs.len() as u32);
        let owned: &'static str = Box::leak(s.to_owned().into_boxed_str());
        self.strs.push(owned);
        self.map.insert(owned, y);
        y
    }
    /// If the text is a name already.
    pub fn known(&self, s: &str) -> Option<Sym> {
        self.map.get(s).copied().or_else(|| self.base.as_ref()?.known(s))
    }
    #[inline]
    pub fn str(&self, s: Sym) -> &'static str {
        match &self.base {
            Some(b) if s.0 < self.from => b.str(s),
            _ => self.strs[(s.0 - self.from) as usize],
        }
    }
}

impl crate::save::Save for Interner {
    fn put(&self, o: &mut crate::save::Out) {
        let ends: Vec<u32> = self.strs.iter().scan(0, |n, s| { *n += s.len() as u32; Some(*n) }).collect();
        ends.put(o);
        self.strs.concat().put(o);
    }
    fn get(i: &mut crate::save::In) -> Interner {
        let ends: Vec<u32> = Vec::get(i);
        let all: &'static str = Box::leak(String::get(i).into_boxed_str());
        let mut from = 0;
        let strs: Vec<&'static str> = ends.iter().map(|e| &all[std::mem::replace(&mut from, *e as usize)..*e as usize]).collect();
        let mut map = FxMap::with_capacity_and_hasher(strs.len() * 5 / 4, Default::default());
        map.extend(strs.iter().zip(0..).map(|(s, i)| (*s, Sym(i))));
        Interner { map, strs, base: None, from: 0 }
    }
}

#[test]
fn interning_is_stable() {
    let mut i = Interner::new();
    let a = i.intern("foo");
    let b = i.intern("bar");
    assert_ne!(a, b);
    assert_eq!(a, i.intern("foo"));
    assert_eq!(i.str(b), "bar");
    let i = std::sync::Arc::new(i);
    let mut j = Interner::over(i.clone());
    assert_eq!(j.intern("bar"), b);
    let c = j.intern("baz");
    assert!(c != a && c != b && i.known("baz").is_none());
    assert_eq!((j.str(a), j.str(c)), ("foo", "baz"));
}

//! Pragmas at the top of the file, and imports in their order.
use super::comments::Comment;
use super::print::Printer;
use super::tree::{Tk, K, N};
use super::Lines;

/// Names in a `LANGUAGE` pragma.
pub fn extensions(c: &Comment) -> Option<Vec<String>> {
    let s = c.text.join(" ");
    let s = s.strip_prefix("{-#")?.strip_suffix("#-}")?.trim();
    let (word, rest) = s.split_once(char::is_whitespace)?;
    word.eq_ignore_ascii_case("LANGUAGE").then(|| rest.split(',').map(|e| e.trim().to_string()).filter(|e| !e.is_empty()).collect())
}

/// A pragma for the compiler, with the comments above it.
pub struct Top {
    notes: Vec<Comment>,
    /// Decides the order: some extensions change what others mean.
    class: u32,
    text: String,
}

/// Takes the pragmas before `end` out of the comments.
pub fn pragmas(l: Vec<Comment>, end: u32, lines: &Lines) -> (Vec<Top>, Vec<Comment>) {
    let (mut out, mut held): (Vec<Top>, Vec<Comment>) = (Vec::new(), Vec::new());
    let mut it = l.into_iter().peekable();
    while let Some(c) = it.next_if(|c| c.sp.lo < end) {
        let mut found: Vec<(u32, String)> = Vec::new();
        if let Some(l) = extensions(&c) {
            for e in l {
                let class = match e.as_str() {
                    "Haskell98" | "Haskell2010" | "GHC2021" | "GHC2024" => 0,
                    "ImplicitPrelude" | "CUSKs" => 3,
                    _ if e.starts_with("No") && e[2..].starts_with(char::is_uppercase) => 2,
                    _ => 1,
                };
                found.push((class, format!("{{-# LANGUAGE {e} #-}}")));
            }
        } else if let Some(s) = c.text[0].strip_prefix("{-#").filter(|s| c.text.len() == 1 && ["OPTIONS_GHC", "OPTIONS_HADDOCK"].iter().any(|w| s.split_whitespace().next().is_some_and(|x| x.eq_ignore_ascii_case(w)))) {
            let w: Vec<&str> = s.trim_end_matches("#-}").split_whitespace().collect();
            found.push((if w[0].eq_ignore_ascii_case("OPTIONS_HADDOCK") { 5 } else { 4 }, format!("{{-# {} #-}}", w.join(" "))));
        }
        if found.is_empty() {
            held.push(c);
            continue;
        }
        let line = lines.of(c.sp.hi);
        held.extend(it.next_if(|n| lines.of(n.sp.lo) == line && !n.pragma() && n.sp.lo < end));
        for (class, text) in found {
            out.push(Top { notes: std::mem::take(&mut held), class, text });
        }
    }
    held.extend(it);
    out.sort_by(|a, b| (a.class, &a.text).cmp(&(b.class, &b.text)));
    // Of two that are the same, one is enough.
    let mut one: Vec<Top> = Vec::new();
    for t in out {
        match one.last_mut().filter(|o| o.text == t.text) {
            Some(o) => o.notes.extend(t.notes),
            None => one.push(t),
        }
    }
    (one, held)
}

impl Printer<'_> {
    pub fn pragmas(&mut self, l: &[Top]) {
        for t in l {
            for c in &t.notes {
                self.comment_now(c);
                self.newline();
            }
            self.txt(&t.text);
            self.newline();
        }
    }
}

/// Imports by module, with those that differ only in their lists put together, and
/// each list by name. The `Prelude` that is there without an import comes last.
pub fn sorted(src: &str, toks: &[Tk], l: &[N], implicit: bool) -> Vec<N> {
    let text = |n: &N| text(src, toks, n);
    // Ordinary names, then `type` ones; letters before signs.
    let order = |n: &N| {
        let s = text(if n.k == K::Item { &n.c[1] } else { n });
        let bare = s.trim_matches(['(', ')']).to_string();
        (n.k == K::Item && n.c[0].k != K::None, !bare.starts_with(char::is_alphanumeric), bare)
    };
    let tidy = |n: &mut N| {
        // `..` stays where it is.
        let all = n.c.iter().position(|x| text(x) == "..");
        let dots = all.map(|i| n.c[i].clone());
        n.c.retain(|x| text(x) != "..");
        n.c.sort_by_key(|x| order(x));
        n.c.dedup_by(|b, a| order(a) == order(b) && merge(a, b, &text));
        if let (Some(i), Some(d)) = (all, dots) {
            n.c.insert(i.min(n.c.len()), d);
        }
    };
    let mut out: Vec<N> = l.to_vec();
    let has = |n: &N| n.k != K::None;
    let id = |n: &N| {
        let opt = |n: &N| has(n).then(|| text(n));
        let module = text(&n.c[2]);
        // `{-# SOURCE #-}` is about one import only.
        let alone = src[n.sp.lo as usize..n.sp.hi as usize].contains("{-#").then_some(n.sp.lo);
        (implicit && module == "Prelude", opt(&n.c[1]), module, has(&n.c[7]), has(&n.c[0]) || has(&n.c[3]), opt(&n.c[4]), has(&n.c[6]).then(|| has(&n.c[5])), alone)
    };
    out.sort_by_key(|n| id(n));
    let mut one: Vec<N> = Vec::new();
    for n in out {
        match one.last_mut().filter(|o| id(o) == id(&n)) {
            Some(o) => {
                let (mut a, b) = if o.sp.lo < n.sp.lo { (o.clone(), n) } else { (n, o.clone()) };
                a.sp.hi = a.sp.hi.max(b.sp.hi);
                if has(&a.c[6]) {
                    // On several lines, as the two were.
                    a.c[6].sp.hi = b.c[6].sp.hi;
                    let more = b.c[6].c.clone();
                    a.c[6].c.extend(more);
                }
                *o = a;
            }
            None => one.push(n),
        }
    }
    for n in &mut one {
        tidy(&mut n.c[6]);
        n.c[6].c.iter_mut().for_each(|i| tidy(&mut i.c[2]));
    }
    one
}

/// Adds the names below `b` to those of the same item `a`.
fn merge(a: &mut N, b: &N, text: &dyn Fn(&N) -> String) -> bool {
    if a.k != K::Item {
        return true;
    }
    let all = |n: &N| n.c[2].c.iter().any(|x| text(x) == "..");
    if a.c[2].k == K::None || all(b) && !all(a) {
        a.c[2] = b.c[2].clone();
    } else if b.c[2].k != K::None && !all(a) {
        a.c[2].c.extend(b.c[2].c.iter().cloned());
    }
    true
}

fn text(src: &str, toks: &[Tk], n: &N) -> String {
    toks[n.t0 as usize..n.t1 as usize].iter().map(|t| &src[t.sp.lo as usize..t.sp.hi as usize]).collect()
}

/// All that an import says, to compare two of them.
pub fn describe(src: &str, toks: &[Tk], n: &N) -> String {
    let c: Vec<String> = n.c.iter().map(|x| match x.k {
        K::None => "-".to_string(),
        K::Atom => text(src, toks, x),
        _ => describe(src, toks, x),
    }).collect();
    let qualified = n.k == K::Import && (n.c[0].k != K::None || n.c[3].k != K::None);
    match n.k {
        K::Import => format!("{qualified} {} {} {} {} {} {}", c[1], c[2], c[4], c[5], c[6], c[7]),
        _ => format!("({})", c.join(" ")),
    }
}

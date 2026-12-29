//! C libraries that a single file names in full, as in
//! `import C "github.com/raysan5/raylib@6.2/raylib.h" as R`.
//!
//! Such a file has no lockfile and nothing is written next to it. What a tag or branch
//! meant is remembered for this machine in `refs`, one file for each, so that a program
//! stays the same until it is asked to look again. The files are written like a lockfile.
use crate::clib::{CLib, Found, Origin};
use crate::github::{is_commit, Repo};
use crate::lock::{Lock, LockedC, Pin};
use crate::manifest::repo_name;
use crate::store::{io, write_file, Home};
use crate::{cbuild, project};
use std::path::PathBuf;

type Res<T> = Result<T, String>;

/// `github.com/USER/REPO[/FOLDER][@REF]/HEADER`.
#[derive(Clone, Debug, PartialEq)]
pub struct Address {
    pub repo: Repo,
    /// What the text can mean: a ref, if it names one, and the header. There are several
    /// if the ref may have slashes. The likely one comes first.
    pub ways: Vec<(Option<String>, String)>,
}

impl Address {
    pub fn parse(s: &str) -> Res<Address> {
        let form = || format!("`{s}' does not name a header; write github.com/USER/REPOSITORY@VERSION/HEADER.h");
        let (repo, ways) = match s.split_once('@') {
            Some((repo, rest)) => {
                let l: Vec<&str> = rest.split('/').collect();
                // A commit is all of the first part.
                let n = if is_commit(l[0]) { 2 } else { l.len() };
                (Repo::parse(repo)?.0, (1..n.min(l.len())).map(|k| (Some(l[..k].join("/")), l[k..].join("/"))).collect::<Vec<_>>())
            }
            None => {
                let at = s.find("github.com/").ok_or_else(form)? + "github.com/".len();
                let mut cuts = s[at..].match_indices('/').map(|m| at + m.0);
                let cut = cuts.nth(1).ok_or_else(form)?;
                (Repo::parse(&s[..cut])?.0, vec![(None, s[cut + 1..].to_string())])
            }
        };
        let good = |(r, h): &(Option<String>, String)| {
            let r = r.as_deref().unwrap_or("x");
            crate::github::inner_path(h) && cimport::valid_header(h) && !r.starts_with('-') && r.split('/').all(|p| !p.is_empty()) && r.chars().all(|c| c.is_ascii_alphanumeric() || "_-+./".contains(c))
        };
        if ways.is_empty() || !ways.iter().all(good) || !ways[0].1.contains('.') {
            return Err(form());
        }
        Ok(Address { repo, ways })
    }
    /// With this ref, as it is written in a program.
    pub fn text(&self, at: &str) -> String {
        format!("{}@{at}/{}", self.repo.url(), self.ways[0].1)
    }
}

/// A library for one of the ways to read an address.
#[derive(Clone, Debug, PartialEq)]
pub struct Known {
    pub pin: Pin,
    pub header: String,
}

fn file(home: &Home, repo: &Repo, at: Option<&str>) -> PathBuf {
    let word = |s: &str| s.replace('+', "%2B").replace('/', "+");
    home.dir.join("refs").join(format!("{}{}", word(&repo.path), at.map(|a| format!("@{}", word(a))).unwrap_or_default()))
}

fn read(home: &Home, repo: &Repo, at: Option<&str>) -> Res<Option<Pin>> {
    let p = file(home, repo, at);
    let text = match std::fs::read_to_string(&p) {
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        t => t.map_err(|e| io(&p, e))?,
    };
    let l = Lock::parse(&text).map_err(|e| format!("{}:{e}; delete the file to make it again", p.display()))?;
    let pin = l.c_libs.into_iter().find_map(|l| l.pin).filter(|x| x.repo.path == repo.path);
    Ok(pin.map(|p| Pin { repo: repo.clone(), ..p }))
}

/// What `shsc link` would call it.
pub fn name(r: &Repo) -> String {
    repo_name(r)
}
fn lib(pin: &Pin) -> CLib {
    CLib { name: repo_name(&pin.repo), origin: Origin::Github { repo: pin.repo.clone(), at: pin.at.clone() }, ..CLib::default() }
}

/// What this machine knows about an address, without the network.
pub fn known(home: &Home, a: &Address) -> Res<Option<Known>> {
    for (at, header) in &a.ways {
        if let Some(pin) = read(home, &a.repo, at.as_deref())? {
            return Ok(Some(Known { pin, header: header.clone() }));
        }
    }
    Ok(None)
}

/// Finds out what an address means and remembers it. The notes are for the user.
pub fn look(home: &Home, a: &Address) -> Res<(Known, Vec<String>)> {
    let mut wrong = None;
    for (at, header) in &a.ways {
        let (commit, name) = match a.repo.commit(at.as_deref()) {
            Ok(c) => c,
            Err(e) if e.contains(" has no tag, branch or commit ") => {
                wrong.get_or_insert(e);
                continue;
            }
            Err(e) => return Err(e),
        };
        // The commit is known now, so this does not ask for the ref again.
        let l = CLib { name: repo_name(&a.repo), origin: Origin::Github { repo: a.repo.clone(), at: commit }, ..CLib::default() };
        let mut pin = project::lock_c(home, &home.dir, &l)?.pin.ok_or("this library has no commit")?;
        pin.at = name;
        let old = read(home, &a.repo, at.as_deref())?;
        let mut notes = Vec::new();
        match (&old, at) {
            (Some(o), Some(at)) if o.commit != pin.commit => {
                notes.push(format!("{at} of {} was {} and is now {}", a.repo.url(), &o.commit[..12], &pin.commit[..12]));
            }
            (o, None) if o.as_ref().is_none_or(|o| o.commit != pin.commit) => {
                notes.push(format!("the import names no version of {}, so this takes the newest, {}; to keep to it, write\n  import C \"{}\"", a.repo.url(), pin.at, a.text(&pin.at)));
            }
            _ => {}
        }
        for r in [at.as_deref(), Some(&pin.at)] {
            // A tag that was looked up before stays what it was.
            if r == at.as_deref() || read(home, &a.repo, r)?.is_none() {
                let l = LockedC { name: l.name.clone(), version: None, how: crate::clib::How::Built, pin: Some(pin.clone()) };
                let text = Lock { c_libs: vec![l], ..Lock::default() }.text();
                let body = text.split_once('\n').map_or("", |t| t.1);
                write_file(&file(home, &a.repo, r), format!("# What this meant on this machine. `shsc fetch --update' looks again.\n{body}").as_bytes())?;
            }
        }
        return Ok((Known { pin, header: header.clone() }, notes));
    }
    Err(wrong.unwrap_or_else(|| "this address has no header".into()))
}

impl Known {
    /// The library, built if it has to be and `build` allows it.
    pub fn find(&self, home: &Home, build: bool) -> Res<Found> {
        cbuild::find(home, &home.dir, &lib(&self.pin), Some(&self.pin), build)
    }
    /// The files of the repository, for headers that are not installed.
    pub fn source(&self, home: &Home) -> Option<PathBuf> {
        let p = &self.pin;
        Some(p.repo.fetched_with(home, &p.commit, &p.modules)?.dir.join(&p.repo.dir))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn addresses() {
        let p = |s: &str| {
            let a = Address::parse(s)?;
            Ok::<_, String>(format!("{} {}", a.repo.url(), a.ways.iter().map(|(r, h)| format!("{}:{h}", r.as_deref().unwrap_or("?"))).collect::<Vec<_>>().join(" ")))
        };
        let is = |s: &str, w: &str| assert_eq!(p(s).as_deref(), Ok(w), "{s}");
        is("github.com/raysan5/raylib@6.2/raylib.h", "github.com/raysan5/raylib 6.2:raylib.h");
        is("https://github.com/a/b@v1/x/y.h", "github.com/a/b v1:x/y.h v1/x:y.h");
        is("github.com/a/b/c@1.8/x.h", "github.com/a/b/c 1.8:x.h");
        is("github.com/a/b/x/y.h", "github.com/a/b ?:x/y.h");
        let c = "0123456789".repeat(4);
        is(&format!("github.com/a/b@{c}/x/y.h"), &format!("github.com/a/b {c}:x/y.h"));
        for s in ["github.com/a/b", "github.com/a/b@1", "github.com/a/b@1/", "github.com/a/b@/x.h", "github.com/a/b@1/../x.h", "github.com/a/b@1//x.h", "github.com/a/b@-x/x.h", "github.com/a/b@1 2/x.h", "github.com/a@1/x.h", "github.com/a/b@1/x\".h"] {
            assert!(p(s).is_err(), "{s} {:?}", p(s));
        }
    }
    #[test]
    fn file_names() {
        let h = Home { dir: "/h".into() };
        let r = Address::parse("github.com/a/b@v1/x.h").unwrap().repo;
        let f = |at| file(&h, &r, at).display().to_string();
        assert_eq!([f(None), f(Some("v1/x")), f(Some("v1+x"))], ["/h/refs/a+b", "/h/refs/a+b@v1+x", "/h/refs/a+b@v1%2Bx"]);
    }
}

//! Packages from GitHub: which commit a tag or branch means, and its files.
//!
//! Tags and branches are read the way git does it, over HTTPS, so there is no
//! limit on requests and no account needed.
use crate::fetch;
use crate::store::{Entry, Home};
use crate::version::Version;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Repo {
    /// `user/name`
    pub path: String,
    /// Where the package is in the repository, or empty.
    pub dir: String,
}

/// A name or path segment that is safe in URLs and file names.
fn plain(s: &str) -> bool {
    !s.is_empty() && s != "." && s != ".." && s.chars().all(|c| c.is_ascii_alphanumeric() || "-_.".contains(c))
}

impl Repo {
    /// Reads `github.com/user/name/dir`, also as an address copied from a browser,
    /// which may name a tag, branch or commit.
    pub fn parse(s: &str) -> Result<(Repo, Option<String>), String> {
        let bad = || format!("`{s}' is not the address of a GitHub repository");
        let t = s.trim_start_matches("https://").trim_start_matches("www.");
        let t = t.strip_prefix("github.com/").ok_or_else(bad)?;
        let t = t.split(['#', '?']).next().unwrap().trim_end_matches('/');
        let mut parts = t.split('/');
        let user = parts.next().unwrap_or("");
        let name = parts.next().unwrap_or("");
        let name = name.strip_suffix(".git").unwrap_or(name);
        let rest: Vec<&str> = parts.collect();
        let (at, dir) = match rest[..] {
            // Branches with a slash cannot be told from directories here.
            ["tree" | "blob", r, ref d @ ..] => (Some(r), d.to_vec()),
            ["commit", r] => (Some(r), vec![]),
            ["releases", "tag", r] => (Some(r), vec![]),
            ["releases", ..] | ["tags"] => (None, vec![]),
            _ => (None, rest),
        };
        if !plain(user) || !plain(name) || !dir.iter().all(|d| plain(d)) {
            return Err(bad());
        }
        Ok((Repo { path: format!("{user}/{name}"), dir: dir.join("/") }, at.map(str::to_string)))
    }

    pub fn url(&self) -> String {
        let slash = if self.dir.is_empty() { "" } else { "/" };
        format!("github.com/{}{slash}{}", self.path, self.dir)
    }

    /// The commit for a tag, branch or commit. Without one it is the highest version
    /// tag, or else the default branch. Also returns what to write down.
    pub fn commit(&self, at: Option<&str>) -> Result<(String, String), String> {
        if let Some(a) = at.filter(|a| is_commit(a)) {
            return Ok((a.to_string(), a.to_string()));
        }
        let url = format!("https://github.com/{}.git/info/refs?service=git-upload-pack", self.path);
        // GitHub asks for a login when there is no such repository.
        let raw = fetch::get(&url, "*/*", 64 << 20).map_err(|e| match e.contains("401") || e.contains("not found") {
            true => format!("there is no public repository github.com/{}", self.path),
            false => e,
        })?;
        let refs = Refs::parse(&raw).ok_or_else(|| format!("{url}: cannot understand the answer"))?;
        let Some(at) = at else {
            let version = |r: &str| {
                let t = r.strip_prefix("refs/tags/")?;
                Version::parse(t.strip_prefix('v').unwrap_or(t)).filter(|v| v.0.len() > 1 && !t.contains('-')).map(|v| (v, t.to_string()))
            };
            if let Some((_, t)) = refs.list.iter().filter_map(|r| version(&r.0)).max() {
                return Ok((refs.get(&format!("refs/tags/{t}")).unwrap(), t));
            }
            let head = refs.get("HEAD").ok_or_else(|| format!("github.com/{} is empty", self.path))?;
            return Ok((head.clone(), refs.head.unwrap_or(head)));
        };
        for kind in ["refs/tags/", "refs/heads/"] {
            if let Some(c) = refs.get(&format!("{kind}{at}")) {
                return Ok((c, at.to_string()));
            }
        }
        if at.len() >= 7 && at.bytes().all(|c| c.is_ascii_hexdigit()) {
            let url = format!("https://api.github.com/repos/{}/commits/{at}", self.path);
            // It answers 422 when there is no such commit.
            let c = match fetch::get(&url, "application/vnd.github.sha", 1 << 10) {
                Err(e) if e.contains("422") || e.contains("not found") => Vec::new(),
                c => c?,
            };
            let c = String::from_utf8_lossy(&c).trim().to_string();
            if is_commit(&c) && c.starts_with(&at.to_ascii_lowercase()) {
                return Ok((c.clone(), c));
            }
        }
        Err(format!("github.com/{} has no tag, branch or commit `{at}'", self.path))
    }

    /// The files of the whole repository at a commit.
    fn key(&self, commit: &str) -> String {
        format!("github+{}+{commit}", self.path.replace('/', "+"))
    }
    pub fn fetched(&self, home: &Home, commit: &str) -> Option<Entry> {
        home.by_archive(&self.key(commit))
    }
    pub fn fetch(&self, home: &Home, commit: &str) -> Result<Entry, String> {
        if let Some(e) = self.fetched(home, commit) {
            return Ok(e);
        }
        let (label, key) = (self.path.replace('/', "+"), self.key(commit));
        eprintln!("Fetching github.com/{} {}", self.path, &commit[..12]);
        // The archive's own hash depends on how GitHub compressed it that day. What
        // the lockfile holds is the hash of the files.
        home.add(&label, &key, &format!("https://codeload.github.com/{}/tar.gz/{commit}", self.path), None)
    }
}

pub fn is_commit(s: &str) -> bool {
    s.len() == 40 && s.bytes().all(|c| c.is_ascii_digit() || (b'a'..=b'f').contains(&c))
}

struct Refs {
    list: Vec<(String, String)>,
    /// The default branch.
    head: Option<String>,
}

impl Refs {
    /// Git's list of refs: lines that start with their length in hex.
    fn parse(raw: &[u8]) -> Option<Refs> {
        let mut r = Refs { list: Vec::new(), head: None };
        let mut i = 0;
        while i < raw.len() {
            let n = usize::from_str_radix(std::str::from_utf8(raw.get(i..i + 4)?).ok()?, 16).ok()?;
            if n < 4 {
                i += 4;
                continue;
            }
            let line = String::from_utf8_lossy(raw.get(i + 4..i + n)?).into_owned();
            i += n;
            let line = line.trim_end();
            if line.starts_with('#') {
                continue;
            }
            let (line, caps) = line.split_once('\0').unwrap_or((line, ""));
            for c in caps.split(' ') {
                if let Some(b) = c.strip_prefix("symref=HEAD:refs/heads/") {
                    r.head = Some(b.to_string());
                }
            }
            let (hash, name) = line.split_once(' ')?;
            if is_commit(hash) {
                r.list.push((name.to_string(), hash.to_string()));
            }
        }
        Some(r)
    }
    fn get(&self, name: &str) -> Option<String> {
        let find = |n: &str| self.list.iter().find(|r| r.0 == n).map(|r| r.1.clone());
        // An annotated tag is an object of its own; `^{}` is the commit behind it.
        find(&format!("{name}^{{}}")).or_else(|| find(name))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn addresses() {
        let p = |s: &str| Repo::parse(s).map(|(r, a)| (r.path, r.dir, a.unwrap_or_default()));
        let is = |s: &str, a: &str, b: &str, c: &str| assert_eq!(p(s), Ok((a.into(), b.into(), c.into())));
        is("github.com/a/b", "a/b", "", "");
        is("https://github.com/a/b.git", "a/b", "", "");
        is("https://github.com/a/b/tree/v1/x/y", "a/b", "x/y", "v1");
        is("https://github.com/a/b/releases/tag/v1.2", "a/b", "", "v1.2");
        is("github.com/a/b/core?tab=readme#x", "a/b", "core", "");
        for s in ["github.com/a", "github.com/a/..", "github.com/a/b/../c", "gitlab.com/a/b", "github.com/a/b c"] {
            assert!(p(s).is_err(), "{s}");
        }
    }
    #[test]
    fn refs() {
        let (a, b) = ("a".repeat(40), "b".repeat(40));
        let mut raw = b"001e# service=git-upload-pack\n0000".to_vec();
        for l in [format!("{a} HEAD\0x symref=HEAD:refs/heads/dev y\n"), format!("{a} refs/tags/v1\n"), format!("{b} refs/tags/v1^{{}}\n")] {
            raw.extend(format!("{:04x}{l}", l.len() + 4).bytes());
        }
        raw.extend(b"0000");
        let r = Refs::parse(&raw).unwrap();
        assert_eq!((r.head.as_deref(), r.get("HEAD"), r.get("refs/tags/v1")), (Some("dev"), Some(a), Some(b)));
        assert!(Refs::parse(b"00ffshort").is_none());
    }
}

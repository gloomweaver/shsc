//! Packages from GitHub: which commit a tag or branch means, and its files.
//!
//! Tags and branches are read the way git does it, over HTTPS, so there is no
//! limit on requests and no account needed.
use crate::fetch::{self, sha256};
use crate::json::Json;
use crate::store::{Entry, Home};
use crate::version::Version;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Repo {
    /// `user/name`
    pub path: String,
    /// Where the package is in the repository, or empty.
    pub dir: String,
}

/// A git submodule: a repository that belongs in a folder of another one. The archives
/// that GitHub makes leave the folder empty.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Module {
    pub path: String,
    /// `user/name`
    pub repo: String,
    pub commit: String,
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
                tagged(t, self.path.split('/').nth(1)?).map(|v| (v, t.to_string()))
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

impl Repo {
    /// All submodules at a commit, also those of submodules, and what to say about
    /// those that shsc cannot fetch. Which commits they are at is not in the archive.
    pub fn modules(&self, home: &Home, commit: &str) -> Result<(Vec<Module>, Vec<String>), String> {
        let (mut out, mut notes) = (Vec::new(), Vec::new());
        let mut todo = vec![(String::new(), self.path.clone(), commit.to_string())];
        while let Some((at, path, commit)) = todo.pop() {
            let repo = Repo { path, dir: String::new() };
            let Ok(text) = std::fs::read_to_string(repo.fetch(home, &commit)?.dir.join(".gitmodules")) else { continue };
            let wanted = gitmodules(&text, &repo.path);
            if wanted.is_empty() {
                continue;
            }
            let url = format!("https://api.github.com/repos/{}/git/trees/{commit}?recursive=1", repo.path);
            let raw = fetch::get(&url, "application/vnd.github+json", 64 << 20).map_err(|e| match e.contains("403") || e.contains("429") {
                true => format!("GitHub does not say now which submodules github.com/{} has, as it only answers some questions each hour; try again later", repo.path),
                false => e,
            })?;
            let json = Json::parse(&String::from_utf8_lossy(&raw)).map_err(|e| format!("{url}: {e}"))?;
            let Some(Json::List(files)) = json.get("tree") else { return Err(format!("{url}: cannot understand the answer")) };
            for (path, from) in wanted {
                let is = |f: &&Json| f.get("path").and_then(Json::str) == Some(&path) && f.get("type").and_then(Json::str) == Some("commit");
                // What git itself has forgotten is no submodule any more.
                let Some(sha) = files.iter().find(is).and_then(|f| f.get("sha")?.str()).filter(|s| is_commit(s)) else { continue };
                let full = format!("{at}{path}");
                let Ok(name) = from else {
                    notes.push(format!("the submodule {full} of github.com/{} is not on GitHub, so it is left out", self.path));
                    continue;
                };
                if out.len() > 200 || full.len() > 400 {
                    return Err(format!("github.com/{} has too many submodules", self.path));
                }
                todo.push((format!("{full}/"), name.clone(), sha.into()));
                out.push(Module { path: full, repo: name, commit: sha.into() });
            }
        }
        out.sort_by(|a, b| a.path.cmp(&b.path));
        Ok((out, notes))
    }

    /// As one key, which changes when a submodule does.
    fn key_with(&self, commit: &str, modules: &[Module]) -> String {
        let list: String = modules.iter().map(|m| format!("{} {} {}\n", m.path, m.repo, m.commit)).collect();
        format!("{}+{}", self.key(commit), &sha256(list.as_bytes())[..16])
    }
    pub fn fetched_with(&self, home: &Home, commit: &str, modules: &[Module]) -> Option<Entry> {
        match modules {
            [] => self.fetched(home, commit),
            _ => home.by_archive(&self.key_with(commit, modules)),
        }
    }
    /// The files of the repository with its submodules in place.
    pub fn fetch_with(&self, home: &Home, commit: &str, modules: &[Module]) -> Result<Entry, String> {
        if let Some(e) = self.fetched_with(home, commit, modules) {
            return Ok(e);
        }
        let mut parts = vec![(String::new(), self.fetch(home, commit)?.dir)];
        for m in modules {
            parts.push((m.path.clone(), Repo { path: m.repo.clone(), dir: String::new() }.fetch(home, &m.commit)?.dir));
        }
        match modules {
            [] => self.fetch(home, commit),
            _ => home.assemble(&self.path.replace('/', "+"), &self.key_with(commit, modules), &parts),
        }
    }
}

/// A path inside a repository.
pub fn inner_path(s: &str) -> bool {
    !s.is_empty() && s.split('/').all(|p| !p.is_empty() && p != "." && p != ".." && p != ".git" && !p.contains(['\0', '\n', '\\']))
}
/// `user/name`.
pub fn repo_path(s: &str) -> bool {
    s.split_once('/').is_some_and(|(u, n)| plain(u) && plain(n))
}

/// Paths and repositories in a `.gitmodules`, or the address if that is not on GitHub.
fn gitmodules(text: &str, parent: &str) -> Vec<(String, Result<String, String>)> {
    let mut all: Vec<[String; 3]> = Vec::new();
    for l in text.lines().map(str::trim) {
        if l.starts_with('[') {
            all.push(Default::default());
        } else if let (Some((k, v)), Some(m)) = (l.split_once('='), all.last_mut()) {
            if let Some(i) = ["path", "url", "update"].iter().position(|x| x.eq_ignore_ascii_case(k.trim())) {
                m[i] = v.trim().trim_matches('"').to_string();
            }
        }
    }
    let on_github = |url: &str| -> Option<String> {
        let mut path = match ["https://github.com/", "http://github.com/", "https://www.github.com/", "git://github.com/", "git@github.com:", "ssh://git@github.com/"].iter().find_map(|p| url.strip_prefix(p)) {
            Some(p) => p.to_string(),
            // Seen from the address of the repository itself.
            None if url.starts_with("../") || url.starts_with("./") => {
                let mut l: Vec<&str> = parent.split('/').collect();
                for p in url.split('/').filter(|p| !p.is_empty()) {
                    match p {
                        "." => {}
                        ".." => drop(l.pop()?),
                        p => l.push(p),
                    }
                }
                l.join("/")
            }
            None => return None,
        };
        path = path.trim_end_matches('/').to_string();
        path = path.strip_suffix(".git").map_or(path.clone(), str::to_string);
        Some(path).filter(|p| repo_path(p))
    };
    let used = all.into_iter().filter(|m| m[2] != "none").map(|[path, url, _]| (path.trim_end_matches('/').to_string(), on_github(&url).ok_or(url)));
    used.filter(|m| inner_path(&m.0)).collect()
}

/// The version that a tag names: `1.2`, `v1.2`, and for the repository `x' also `x-1.2'.
fn tagged(t: &str, name: &str) -> Option<Version> {
    let own = t.get(..name.len()).filter(|p| p.eq_ignore_ascii_case(name)).and_then(|_| t[name.len()..].strip_prefix(['-', '_']));
    // Such as `curl-8_17_0'.
    let own = own.map(|t| t.replace('_', "."));
    let t = own.as_deref().or_else(|| ["version-", "release-"].iter().find_map(|p| t.strip_prefix(p))).unwrap_or(t);
    Version::parse(t.strip_prefix('v').unwrap_or(t)).filter(|v| v.0.len() > 1 && !t.contains('-'))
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
    fn versions_in_tags() {
        let v = |t: &str| tagged(t, "jq").map(|v| v.to_string()).unwrap_or_default();
        assert_eq!(["1.8", "v1.8.1", "jq-1.8", "version-3.5.1", "v2", "jq-1.8rc1", "1.8-rc1", "other-1.2", "jq-1_9_0", "\u{e9}\u{e9}"].map(v), ["1.8", "1.8.1", "1.8", "3.5.1", "", "", "", "", "1.9.0", ""]);
    }
    #[test]
    fn submodules() {
        let t = "[submodule \"x\"]\n\tpath = deps/x\n\turl = https://github.com/a/x.git\n[submodule \"y\"]\n  path=y\n  url = ../y\n[submodule \"z\"]\npath = z\nurl = https://gitlab.com/a/z\n[submodule \"n\"]\npath = n\nurl = git@github.com:b/n\nupdate = none\n[submodule \"s\"]\npath = s\nurl = git@github.com:b/s.git\n[submodule \"e\"]\npath = ../evil\nurl = ../y\n";
        let l: Vec<String> = gitmodules(t, "a/b").into_iter().map(|(p, r)| format!("{p} {}", r.unwrap_or_else(|u| format!("not {u}")))).collect();
        assert_eq!(l, ["deps/x a/x", "y a/y", "z not https://gitlab.com/a/z", "s b/s"]);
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

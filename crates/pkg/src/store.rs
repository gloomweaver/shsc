//! The store that all projects on a machine share: `~/.shsc`, or `SHSC_HOME`.
//!
//! ```text
//! index/hackage.pack            what exists on Hackage
//! store/split-0.2.5-1a2b...     one unpacked package, read-only
//! archives/HASH                 which store entry an archive became
//! cabal/HASH.cabal              revised .cabal files
//! build/HASH                    compiled programs
//! ```
//!
//! An entry's name ends with the hash of its files, so an entry never changes and
//! two projects that use the same package read the same files. Entries appear by
//! renaming a finished directory, which makes concurrent and interrupted
//! downloads harmless.
use crate::fetch::{hex, sha256};
use flate2::read::GzDecoder;
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::fs;
use std::io::{Read, Write};
use std::os::unix::fs::PermissionsExt;
use std::path::{Component, Path, PathBuf};
use std::sync::atomic::{AtomicU32, Ordering};

/// Limits for one package, against archives made to fill the disk.
const MAX_ARCHIVE: u64 = 256 << 20;
const MAX_UNPACKED: u64 = 1 << 30;
const MAX_FILES: usize = 100_000;

pub fn io(p: &Path, e: std::io::Error) -> String {
    format!("{}: {e}", p.display())
}

/// A name in `dir` that nothing else uses.
pub fn temp(dir: &Path, what: &str) -> PathBuf {
    static N: AtomicU32 = AtomicU32::new(0);
    let t = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map_or(0, |t| t.subsec_nanos());
    dir.join(format!(".tmp-{}-{}-{t:x}-{what}", std::process::id(), N.fetch_add(1, Ordering::Relaxed)))
}

/// Writes a file so that others see all of it or nothing.
pub fn write_file(path: &Path, text: &[u8]) -> Result<(), String> {
    let dir = path.parent().unwrap();
    fs::create_dir_all(dir).map_err(|e| io(dir, e))?;
    let t = temp(dir, "file");
    fs::write(&t, text).map_err(|e| io(&t, e))?;
    fs::rename(&t, path).map_err(|e| io(path, e))
}

pub struct Home {
    pub dir: PathBuf,
}

/// An unpacked package.
#[derive(Clone, Debug)]
pub struct Entry {
    pub dir: PathBuf,
    /// Of all its files, see `tree_hash`.
    pub tree: String,
}

impl Home {
    pub fn find() -> Result<Home, String> {
        if let Some(d) = std::env::var_os("SHSC_HOME").filter(|d| !d.is_empty()) {
            let dir = PathBuf::from(d);
            return if dir.is_absolute() { Ok(Home { dir }) } else { Err("SHSC_HOME must be an absolute path".into()) };
        }
        let h = std::env::var_os("HOME").filter(|h| !h.is_empty()).ok_or("neither SHSC_HOME nor HOME is set")?;
        Ok(Home { dir: Path::new(&h).join(".shsc") })
    }

    /// The entry an archive was unpacked to earlier.
    pub fn by_archive(&self, key: &str) -> Option<Entry> {
        let t = fs::read_to_string(self.dir.join("archives").join(key)).ok()?;
        let (name, tree) = t.trim().split_once(' ')?;
        let dir = self.dir.join("store").join(name);
        dir.is_dir().then(|| Entry { dir, tree: tree.to_string() })
    }

    pub fn by_tree(&self, label: &str, tree: &str) -> Option<Entry> {
        let dir = self.dir.join("store").join(entry_name(label, tree));
        dir.is_dir().then(|| Entry { dir, tree: tree.to_string() })
    }

    /// Downloads and unpacks an archive. `key` names it in `archives/`, `want`
    /// is the hash it has to have.
    pub fn add(&self, label: &str, key: &str, url: &str, want: Option<&str>) -> Result<Entry, String> {
        let store = self.dir.join("store");
        fs::create_dir_all(&store).map_err(|e| io(&store, e))?;
        let tgz = temp(&store, "tar.gz");
        let dir = temp(&store, "dir");
        let r = self.add_in(label, key, url, want, &tgz, &dir);
        let _ = fs::remove_file(&tgz);
        let _ = fs::remove_dir_all(&dir);
        r
    }

    fn add_in(&self, label: &str, key: &str, url: &str, want: Option<&str>, tgz: &Path, dir: &Path) -> Result<Entry, String> {
        let mut f = fs::File::create(tgz).map_err(|e| io(tgz, e))?;
        let (got, _) = crate::fetch::download(url, "*/*", MAX_ARCHIVE, &mut f)?;
        drop(f);
        // Nothing looks inside before the hash is right.
        if let Some(w) = want.filter(|w| *w != got) {
            return Err(format!("{url} has SHA-256 {got}, but it should be {w}"));
        }
        let f = std::io::BufReader::new(fs::File::open(tgz).map_err(|e| io(tgz, e))?);
        unpack(f, dir).map_err(|e| format!("{url}: {e}"))?;
        self.keep(label, key, dir)
    }

    /// Makes one entry of several, each in a folder of its own, or `""`.
    pub fn assemble(&self, label: &str, key: &str, parts: &[(String, PathBuf)]) -> Result<Entry, String> {
        let dir = temp(&self.dir.join("store"), "dir");
        let r = parts.iter().try_for_each(|(at, from)| copy_all(from, &dir.join(at))).and_then(|()| self.keep(label, key, &dir));
        let _ = fs::remove_dir_all(&dir);
        r
    }

    /// Moves a finished folder to its place.
    fn keep(&self, label: &str, key: &str, dir: &Path) -> Result<Entry, String> {
        let tree = tree_hash(dir)?;
        let name = entry_name(label, &tree);
        let to = self.dir.join("store").join(&name);
        if !to.is_dir() {
            if let Err(e) = fs::rename(dir, &to) {
                // Someone else may have been faster.
                if !to.is_dir() {
                    return Err(io(&to, e));
                }
            }
        }
        write_file(&self.dir.join("archives").join(key), format!("{name} {tree}\n").as_bytes())?;
        Ok(Entry { dir: to, tree })
    }

    /// Counts the entries, and names those whose files changed.
    pub fn verify(&self) -> Result<(usize, Vec<String>), String> {
        let (mut n, mut bad) = (0, Vec::new());
        let archives = self.dir.join("archives");
        let mut seen = std::collections::BTreeSet::new();
        for e in fs::read_dir(&archives).into_iter().flatten().flatten() {
            let Some(e) = self.by_archive(&e.file_name().to_string_lossy()) else { continue };
            if seen.insert(e.dir.clone()) {
                n += 1;
                if tree_hash(&e.dir).ok().as_deref() != Some(&e.tree) {
                    bad.push(e.dir.display().to_string());
                }
            }
        }
        Ok((n, bad))
    }

    /// Forgets compiled programs that were not used for a month, and those that were not used
    /// for longest if they take more than 1 GB. The last one stays, however large it is.
    pub fn trim_builds(&self) {
        let mut all: Vec<_> = fs::read_dir(self.dir.join("build"))
            .into_iter()
            .flatten()
            .flatten()
            .map(|e| e.path())
            .filter(|p| p.extension().is_some_and(|x| x == "in"))
            .filter_map(|p| {
                let used = fs::metadata(&p).and_then(|m| m.modified()).ok()?;
                let size = fs::metadata(p.with_extension("exe")).map_or(0, |m| m.len());
                Some((used.elapsed().unwrap_or_default().as_secs(), size, p))
            })
            .collect();
        all.sort();
        let mut sum = 0;
        for (i, (age, size, p)) in all.into_iter().enumerate() {
            sum += size;
            if age > 30 * 86400 || i > 0 && sum > 1 << 30 {
                let _ = fs::remove_file(p.with_extension("exe"));
                let _ = fs::remove_file(&p);
            }
        }
    }

    /// A revised `.cabal` file with the given hash.
    pub fn cabal(&self, hash: &str, make: impl FnOnce() -> Result<Vec<u8>, String>) -> Result<String, String> {
        let p = self.dir.join("cabal").join(format!("{hash}.cabal"));
        let b = match fs::read(&p) {
            Ok(b) if sha256(&b) == hash => b,
            _ => {
                let b = make()?;
                let got = sha256(&b);
                if got != hash {
                    return Err(format!("a .cabal file has SHA-256 {got}, but it should be {hash}"));
                }
                write_file(&p, &b)?;
                b
            }
        };
        Ok(String::from_utf8_lossy(&b).into_owned())
    }
}

/// Copies a folder, with what may be executed.
pub fn copy_all(from: &Path, to: &Path) -> Result<(), String> {
    fs::create_dir_all(to).map_err(|e| io(to, e))?;
    for e in fs::read_dir(from).map_err(|e| io(from, e))? {
        let e = e.map_err(|e| io(from, e))?;
        let (p, t) = (e.path(), to.join(e.file_name()));
        if p.is_dir() {
            copy_all(&p, &t)?;
        } else {
            fs::copy(&p, &t).map_err(|e| io(&t, e))?;
        }
    }
    Ok(())
}

fn entry_name(label: &str, tree: &str) -> String {
    format!("{label}-{}", &tree[..16.min(tree.len())])
}

/// Unpacks the one directory at the top of an archive to `to`.
///
/// Archives are not trusted. Paths must stay below the top directory. Links are
/// never created: a link to a file inside the package becomes a copy of the file,
/// and any other link is left out.
pub fn unpack(gz: impl Read, to: &Path) -> Result<(), String> {
    fs::create_dir(to).map_err(|e| io(to, e))?;
    let mut a = tar::Archive::new(GzDecoder::new(gz).take(MAX_UNPACKED + 1));
    let bad = |e: std::io::Error| format!("the archive is damaged: {e}");
    let (mut top, mut size, mut count) = (None, 0u64, 0);
    let mut links: BTreeMap<PathBuf, PathBuf> = BTreeMap::new();
    for e in a.entries().map_err(bad)? {
        let mut e = e.map_err(bad)?;
        let kind = e.header().entry_type();
        if kind.is_pax_global_extensions() || kind.is_pax_local_extensions() {
            continue;
        }
        let full = e.path().map_err(bad)?.into_owned();
        let path = inside(&full).ok_or_else(|| format!("the archive has the unsafe path `{}'", full.display()))?;
        let mut parts = path.components();
        let Some(first) = parts.next() else { continue };
        if *top.get_or_insert(first.as_os_str().to_owned()) != *first.as_os_str() {
            return Err("the archive has more than one directory at the top".into());
        }
        let rel = parts.as_path().to_path_buf();
        count += 1;
        size = size.saturating_add(e.size());
        if count > MAX_FILES || size > MAX_UNPACKED {
            return Err("the archive is too large".into());
        }
        let out = to.join(&rel);
        if kind.is_dir() {
            fs::create_dir_all(&out).map_err(|e| io(&out, e))?;
        } else if kind.is_file() {
            if rel.as_os_str().is_empty() {
                return Err("the archive has a file where its directory should be".into());
            }
            fs::create_dir_all(out.parent().unwrap()).map_err(|e| io(&out, e))?;
            let exec = e.header().mode().unwrap_or(0) & 0o100 != 0;
            // Some old archives hold a file twice; the last one counts.
            let _ = fs::remove_file(&out);
            let mut f = fs::OpenOptions::new().write(true).create_new(true).open(&out).map_err(|e| io(&out, e))?;
            std::io::copy(&mut e, &mut f).map_err(bad)?;
            f.flush().map_err(|e| io(&out, e))?;
            f.set_permissions(fs::Permissions::from_mode(if exec { 0o555 } else { 0o444 })).map_err(|e| io(&out, e))?;
            links.remove(&rel);
        } else if kind.is_symlink() || kind.is_hard_link() {
            let Some(target) = e.link_name().map_err(bad)? else { continue };
            // Hard links are named from the top, symbolic ones from where they are.
            let target = if kind.is_hard_link() {
                inside(&target).and_then(|t| t.strip_prefix(first.as_os_str()).ok().map(Path::to_path_buf))
            } else {
                resolve(rel.parent().unwrap_or(Path::new("")), &target)
            };
            if let Some(t) = target.filter(|t| !t.as_os_str().is_empty()) {
                links.insert(rel, t);
            }
        }
    }
    if top.is_none() {
        return Err("the archive is empty".into());
    }
    for (l, target) in &links {
        let mut t = target;
        let mut steps = 0;
        while let Some(n) = links.get(t).filter(|_| steps < 40) {
            t = n;
            steps += 1;
        }
        let (from, out) = (to.join(t), to.join(l));
        if from.is_file() && !out.exists() {
            fs::create_dir_all(out.parent().unwrap()).map_err(|e| io(&out, e))?;
            size += from.metadata().map_or(0, |m| m.len());
            if size > MAX_UNPACKED {
                return Err("the archive is too large".into());
            }
            fs::copy(&from, &out).map_err(|e| io(&out, e))?;
        }
    }
    if fs::read_dir(to).map_err(|e| io(to, e))?.next().is_none() {
        return Err("the archive has no files".into());
    }
    Ok(())
}

/// A relative path without `..`, or nothing.
fn inside(p: &Path) -> Option<PathBuf> {
    let mut out = PathBuf::new();
    for c in p.components() {
        match c {
            Component::Normal(n) if !n.as_encoded_bytes().contains(&0) => out.push(n),
            Component::CurDir => {}
            _ => return None,
        }
    }
    Some(out)
}

/// Where a link in `dir` leads, if that is inside the package.
fn resolve(dir: &Path, target: &Path) -> Option<PathBuf> {
    let mut out = dir.to_path_buf();
    for c in target.components() {
        match c {
            Component::Normal(n) => out.push(n),
            Component::CurDir => {}
            Component::ParentDir if out.pop() => {}
            _ => return None,
        }
    }
    Some(out)
}

/// One hash for all files of a directory: their paths, contents and whether
/// they can be executed. It does not depend on how an archive was compressed.
pub fn tree_hash(dir: &Path) -> Result<String, String> {
    fn walk(dir: &Path, rel: &Path, out: &mut Vec<(Vec<u8>, String, bool)>) -> Result<(), String> {
        for e in fs::read_dir(dir).map_err(|e| io(dir, e))? {
            let e = e.map_err(|e| io(dir, e))?;
            let (p, r) = (e.path(), rel.join(e.file_name()));
            let m = fs::symlink_metadata(&p).map_err(|e| io(&p, e))?;
            if m.is_dir() {
                walk(&p, &r, out)?;
            } else if m.is_file() {
                let b = fs::read(&p).map_err(|e| io(&p, e))?;
                let exec = m.permissions().mode() & 0o100 != 0;
                out.push((r.as_os_str().as_encoded_bytes().to_vec(), sha256(&b), exec));
            } else {
                return Err(format!("{}: not a file or directory", p.display()));
            }
        }
        Ok(())
    }
    let mut files = Vec::new();
    walk(dir, Path::new(""), &mut files)?;
    files.sort();
    let mut h = Sha256::new();
    for (p, hash, exec) in files {
        h.update(&p);
        h.update([0]);
        h.update(hash);
        h.update(if exec { b"x\n" } else { b"-\n" });
    }
    Ok(hex(&h.finalize()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use tar::{EntryType, Header};

    /// Builds archives byte by byte, since `tar::Builder` refuses bad paths.
    fn archive(files: &[(&str, EntryType, &str)]) -> Vec<u8> {
        let mut out = flate2::write::GzEncoder::new(Vec::new(), flate2::Compression::fast());
        for (path, kind, data) in files {
            let mut h = Header::new_ustar();
            let link = kind.is_symlink() || kind.is_hard_link();
            h.as_old_mut().name[..path.len()].copy_from_slice(path.as_bytes());
            if link {
                h.as_old_mut().linkname[..data.len()].copy_from_slice(data.as_bytes());
            }
            let body = if link { "" } else { data };
            h.set_entry_type(*kind);
            h.set_mode(0o4755);
            h.set_size(body.len() as u64);
            h.set_cksum();
            out.write_all(h.as_bytes()).unwrap();
            out.write_all(body.as_bytes()).unwrap();
            out.write_all(&vec![0; body.len().next_multiple_of(512) - body.len()]).unwrap();
        }
        out.write_all(&[0; 1024]).unwrap();
        out.finish().unwrap()
    }

    fn try_unpack(files: &[(&str, EntryType, &str)]) -> (PathBuf, Result<(), String>) {
        let base = temp(&std::env::temp_dir(), "store-test");
        fs::create_dir(&base).unwrap();
        let r = unpack(&archive(files)[..], &base.join("out"));
        (base, r)
    }

    use EntryType::{Link, Regular, Symlink};

    #[test]
    fn keeps_files_and_copies_inner_links() {
        let (d, r) = try_unpack(
            &[
                ("p-1/a/b.hs", Regular, "b"),
                ("p-1/l1", Symlink, "a/../l2"),
                ("p-1/l2", Symlink, "a/b.hs"),
                ("p-1/h", Link, "p-1/a/b.hs"),
                ("p-1/loop", Symlink, "loop"),
            ],
        );
        r.unwrap();
        for f in ["a/b.hs", "l1", "l2", "h"] {
            let p = d.join("out").join(f);
            assert_eq!(fs::read_to_string(&p).unwrap(), "b");
            let m = fs::symlink_metadata(&p).unwrap();
            assert!(m.is_file() && m.permissions().mode() & 0o7777 == 0o555, "{:o}", m.permissions().mode());
        }
        assert!(!d.join("out/loop").exists());
        assert_eq!(tree_hash(&d.join("out")).unwrap(), tree_hash(&d.join("out")).unwrap());
        fs::remove_dir_all(d).unwrap();
    }

    #[test]
    fn nothing_leaves_the_directory() {
        for bad in ["p/../../evil", "../evil", "/tmp/evil-shsc", "p/a/../../../evil"] {
            let (d, r) = try_unpack(&[("p/ok", Regular, "x"), (bad, Regular, "evil")]);
            assert!(r.is_err(), "{bad}");
            assert!(!d.join("evil").exists() && !Path::new("/tmp/evil-shsc").exists());
            fs::remove_dir_all(d).unwrap();
        }
        // Writing through a link would leave it, if the link existed.
        let (d, r) = try_unpack(&[("p/l", Symlink, "../.."), ("p/l/evil", Regular, "evil"), ("p/pw", Symlink, "/etc/passwd")]);
        r.unwrap();
        assert!(!d.join("evil").exists() && d.join("out/l/evil").is_file() && !d.join("out/pw").exists());
        fs::remove_dir_all(d).unwrap();
    }

    #[test]
    fn one_top() {
        let (d, r) = try_unpack(&[("a/x", Regular, ""), ("b/y", Regular, "")]);
        assert!(r.is_err());
        fs::remove_dir_all(d).unwrap();
    }
}

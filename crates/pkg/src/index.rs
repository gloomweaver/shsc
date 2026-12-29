//! Hackage's package index, kept in a form that can answer questions fast.
//!
//! Hackage publishes one archive with every `.cabal` file and the SHA-256 of
//! every package. It is 140 MB, and 1 GB unpacked. shsc checks it against the hash in
//! `snapshot.json`, then writes `hackage.pack`: for each package the latest
//! `.cabal` file of all its versions, compressed together, and a table of
//! where each package is. Later questions read a few kilobytes.
use crate::cabal::Cabal;
use crate::fetch;
use crate::json::Json;
use crate::store::{io, temp, Home};
use crate::version::{Range, Version};
use flate2::{read::GzDecoder, write::GzEncoder, Compression};
use std::collections::{BTreeMap, HashMap};
use std::fs::File;
use std::io::{BufReader, BufWriter, Read, Seek, SeekFrom, Write};
use std::os::unix::fs::FileExt;
use std::sync::atomic::{AtomicUsize, Ordering};

const MAGIC: &[u8; 8] = b"shscidx1";

#[derive(Clone, Debug)]
pub struct Release {
    pub version: Version,
    /// Of the package's archive. Some very old releases have none.
    pub archive: Option<String>,
    pub revision: u32,
    /// When it was published, in seconds since 1970. Older files here do not say.
    pub time: Option<u64>,
    pub cabal: Vec<u8>,
}

impl Release {
    pub fn parse(&self) -> Result<Cabal, String> {
        Cabal::parse(&String::from_utf8_lossy(&self.cabal))
    }
}

pub struct Package {
    /// Newest first.
    pub releases: Vec<Release>,
    /// Versions its maintainers recommend.
    pub preferred: Range,
}

pub struct Index {
    file: File,
    table: HashMap<String, (u64, u64)>,
}

/// Where the newest entry of a kind is in the unpacked archive.
#[derive(Default, Clone)]
struct Entry {
    cabal: Option<(u64, u64)>,
    count: u32,
    /// When the first one was added.
    time: u64,
    meta: Option<(u64, u64)>,
}

#[derive(Default)]
struct Found {
    versions: BTreeMap<Version, Entry>,
    preferred: Option<(u64, u64)>,
}

impl Index {
    /// Opens the local index, after fetching it if there is none.
    pub fn open(home: &Home) -> Result<Index, String> {
        let path = home.dir.join("index/hackage.pack");
        if !path.exists() {
            Index::update(home)?;
        }
        Index::read(&path).map_err(|e| format!("{}: {e}; delete it to fetch it again", path.display()))
    }

    fn read(path: &std::path::Path) -> Result<Index, String> {
        let s = |e: std::io::Error| e.to_string();
        let mut file = File::open(path).map_err(s)?;
        let len = file.metadata().map_err(s)?.len();
        let mut head = [0; 16];
        file.read_exact(&mut head).map_err(s)?;
        let at = u64::from_le_bytes(head[8..].try_into().unwrap());
        if &head[..8] != MAGIC || at > len {
            return Err("not a package index of this version of shsc".into());
        }
        file.seek(SeekFrom::Start(at)).map_err(s)?;
        let mut text = String::new();
        file.read_to_string(&mut text).map_err(s)?;
        let row = |l: &str| {
            let mut w = l.split(' ');
            Some((w.next()?.to_string(), (w.next()?.parse().ok()?, w.next()?.parse().ok()?)))
        };
        let table = text.lines().map(row).collect::<Option<_>>().ok_or("damaged table")?;
        Ok(Index { file, table })
    }

    pub fn names(&self) -> impl Iterator<Item = &str> {
        self.table.keys().map(String::as_str)
    }

    pub fn package(&self, name: &str) -> Result<Option<Package>, String> {
        let Some(&(at, len)) = self.table.get(name) else { return Ok(None) };
        let bad = |e: &dyn std::fmt::Display| format!("package index, {name}: {e}");
        let mut raw = vec![0; len as usize];
        self.file.read_exact_at(&mut raw, at).map_err(|e| bad(&e))?;
        let mut text = Vec::new();
        GzDecoder::new(&raw[..]).read_to_end(&mut text).map_err(|e| bad(&e))?;
        let mut rest = &text[..];
        let mut line = || -> Option<(Vec<String>, usize)> {
            let n = rest.iter().position(|c| *c == b'\n')?;
            let l = std::str::from_utf8(&rest[..n]).ok()?.split('\t').map(str::to_string).collect();
            rest = &rest[n + 1..];
            Some((l, text.len() - rest.len()))
        };
        let (head, _) = line().ok_or_else(|| bad(&"damaged"))?;
        // A range nobody can read recommends nothing.
        let preferred = Range::parse(&head[0]).unwrap_or(Range::Any);
        let count: usize = head[1].parse().map_err(|e| bad(&e))?;
        let mut releases = Vec::with_capacity(count);
        let mut pos = 0;
        for i in 0..count {
            let (l, end) = line().ok_or_else(|| bad(&"damaged"))?;
            let size: usize = l[3].parse().map_err(|e| bad(&e))?;
            releases.push((l, size));
            if i + 1 == count {
                pos = end;
            }
        }
        let mut out = Vec::with_capacity(count);
        for (l, size) in releases {
            let body = text.get(pos..pos + size).ok_or_else(|| bad(&"damaged"))?;
            pos += size;
            out.push(Release {
                version: Version::parse(&l[0]).ok_or_else(|| bad(&"damaged"))?,
                archive: (l[1] != "-").then(|| l[1].clone()),
                revision: l[2].parse().map_err(|e| bad(&e))?,
                time: l.get(4).and_then(|t| t.parse().ok()),
                cabal: body.to_vec(),
            });
        }
        Ok(Some(Package { releases: out, preferred }))
    }

    /// Whether it says when versions were published. All of a file do, or none.
    pub fn dated(&self) -> bool {
        self.table.keys().next().and_then(|n| self.package(n).ok()?).is_none_or(|p| p.releases.iter().any(|r| r.time.is_some()))
    }

    /// Fetches the index again.
    pub fn update(home: &Home) -> Result<(), String> {
        let dir = home.dir.join("index");
        std::fs::create_dir_all(&dir).map_err(|e| io(&dir, e))?;
        eprintln!("Fetching the Hackage index");
        let gz = temp(&dir, "gz");
        let tar = temp(&dir, "tar");
        let pack = temp(&dir, "pack");
        let r = Index::update_in(&dir, &gz, &tar, &pack);
        for f in [&gz, &tar, &pack] {
            let _ = std::fs::remove_file(f);
        }
        r
    }

    fn update_in(dir: &std::path::Path, gz: &std::path::Path, tar: &std::path::Path, pack: &std::path::Path) -> Result<(), String> {
        // Hackage may publish a new index between two requests; then try again.
        let mut tries = 0;
        loop {
            let (want, len) = published()?;
            let mut f = BufWriter::new(File::create(gz).map_err(|e| io(gz, e))?);
            let (got, _) = fetch::download(&format!("{}/01-index.tar.gz", fetch::HACKAGE), "*/*", len.max(1 << 30), &mut f)?;
            f.flush().map_err(|e| io(gz, e))?;
            if got == want {
                break;
            }
            tries += 1;
            if tries == 3 {
                return Err(format!("the Hackage index has hash {got}, but Hackage publishes {want}"));
            }
        }
        let found = unpack(gz, tar)?;
        write(&found, tar, pack)?;
        let to = dir.join("hackage.pack");
        std::fs::rename(pack, &to).map_err(|e| io(&to, e))
    }
}

/// The hash and length of the current index according to Hackage.
fn published() -> Result<(String, u64), String> {
    let json = |name: &str| -> Result<(Vec<u8>, Json), String> {
        let b = fetch::get(&format!("{}/{name}", fetch::HACKAGE), "application/json", 1 << 20)?;
        let j = Json::parse(&String::from_utf8_lossy(&b)).map_err(|e| format!("{name}: {e}"))?;
        Ok((b, j))
    };
    let meta = |j: &Json, name: &str| -> Option<(String, u64)> {
        let m = j.get("signed")?.get("meta")?.get(&format!("<repo>/{name}"))?;
        let Json::Num(n) = m.get("length")? else { return None };
        Some((m.get("hashes")?.get("sha256")?.str()?.to_string(), *n as u64))
    };
    for _ in 0..3 {
        let (_, stamp) = json("timestamp.json")?;
        let (raw, snap) = json("snapshot.json")?;
        let want = meta(&stamp, "snapshot.json").ok_or("timestamp.json has no hash for the snapshot")?;
        if fetch::sha256(&raw) == want.0 {
            return meta(&snap, "01-index.tar.gz").ok_or("snapshot.json has no hash for the index".into());
        }
    }
    Err("Hackage's snapshot.json does not have the published hash".into())
}

/// Unpacks the index and notes where the latest entries are.
fn unpack(gz: &std::path::Path, tar: &std::path::Path) -> Result<HashMap<String, Found>, String> {
    /// Passes the bytes on and copies them to a file.
    struct Tee<R, W>(R, W);
    impl<R: Read, W: Write> Read for Tee<R, W> {
        fn read(&mut self, b: &mut [u8]) -> std::io::Result<usize> {
            let n = self.0.read(b)?;
            self.1.write_all(&b[..n])?;
            Ok(n)
        }
    }
    let input = BufReader::with_capacity(1 << 20, File::open(gz).map_err(|e| io(gz, e))?);
    let output = BufWriter::with_capacity(1 << 20, File::create(tar).map_err(|e| io(tar, e))?);
    let mut found: HashMap<String, Found> = HashMap::new();
    let bad = |e: std::io::Error| format!("the Hackage index is damaged: {e}");
    let mut a = tar::Archive::new(Tee(GzDecoder::new(input), output));
    for e in a.entries().map_err(bad)? {
        let e = e.map_err(bad)?;
        let path = e.path_bytes();
        let Ok(path) = std::str::from_utf8(&path) else { continue };
        let at = Some((e.raw_file_position(), e.size()));
        let parts: Vec<&str> = path.split('/').collect();
        match parts[..] {
            [name, "preferred-versions"] => found.entry(name.into()).or_default().preferred = at,
            [name, v, file] => {
                let Some(v) = Version::parse(v) else { continue };
                let p = found.entry(name.into()).or_default().versions.entry(v).or_default();
                if file == "package.json" {
                    p.meta = at;
                } else if file.strip_suffix(".cabal") == Some(name) {
                    p.cabal = at;
                    if p.count == 0 {
                        p.time = e.header().mtime().unwrap_or(0);
                    }
                    p.count += 1;
                }
            }
            _ => {}
        }
    }
    a.into_inner().1.flush().map_err(|e| io(tar, e))?;
    found.retain(|_, f| f.versions.values().any(|v| v.cabal.is_some()));
    Ok(found)
}

/// Writes the pack, with a few threads for the compression.
fn write(found: &HashMap<String, Found>, tar: &std::path::Path, pack: &std::path::Path) -> Result<(), String> {
    let mut names: Vec<&String> = found.keys().collect();
    names.sort();
    let src = File::open(tar).map_err(|e| io(tar, e))?;
    let next = AtomicUsize::new(0);
    let threads = std::thread::available_parallelism().map_or(4, |n| n.get()).min(8);
    let parts: Vec<Result<Vec<(usize, Vec<u8>)>, String>> = std::thread::scope(|s| {
        let work = || {
            let mut out = Vec::new();
            loop {
                let i = next.fetch_add(1, Ordering::Relaxed);
                let Some(name) = names.get(i) else { return Ok(out) };
                out.push((i, group(&src, name, &found[*name]).map_err(|e| format!("package index, {name}: {e}"))?));
            }
        };
        let hs: Vec<_> = (0..threads).map(|_| s.spawn(work)).collect();
        hs.into_iter().map(|h| h.join().unwrap()).collect()
    });
    let mut all = Vec::with_capacity(names.len());
    for p in parts {
        all.extend(p?);
    }
    all.sort_by_key(|p| p.0);
    let e = |e| io(pack, e);
    let mut f = BufWriter::new(File::create(pack).map_err(e)?);
    f.write_all(MAGIC).map_err(e)?;
    f.write_all(&[0; 8]).map_err(e)?;
    let (mut at, mut table) = (16u64, String::new());
    for (i, b) in &all {
        f.write_all(b).map_err(e)?;
        table.push_str(&format!("{} {at} {}\n", names[*i], b.len()));
        at += b.len() as u64;
    }
    f.write_all(table.as_bytes()).map_err(e)?;
    let mut f = f.into_inner().map_err(|x| e(x.into_error()))?;
    f.seek(SeekFrom::Start(8)).map_err(e)?;
    f.write_all(&at.to_le_bytes()).map_err(e)?;
    f.sync_all().map_err(e)
}

fn group(src: &File, name: &str, f: &Found) -> Result<Vec<u8>, String> {
    let get = |(at, len): (u64, u64)| -> Result<Vec<u8>, String> {
        let mut b = vec![0; len as usize];
        src.read_exact_at(&mut b, at).map_err(|e| e.to_string())?;
        Ok(b)
    };
    let mut preferred = String::new();
    if let Some(p) = f.preferred {
        let t = String::from_utf8_lossy(&get(p)?).into_owned();
        preferred = t.trim().strip_prefix(name).unwrap_or("").replace(['\n', '\t', '\r'], " ");
    }
    let (mut head, mut bodies, mut n) = (String::new(), Vec::new(), 0);
    for (v, e) in f.versions.iter().rev() {
        let Some(c) = e.cabal else { continue };
        let hash = match e.meta {
            Some(m) => archive_hash(&String::from_utf8_lossy(&get(m)?), name, v),
            None => None,
        };
        let body = get(c)?;
        head.push_str(&format!("{v}\t{}\t{}\t{}\t{}\n", hash.as_deref().unwrap_or("-"), e.count - 1, body.len(), e.time));
        bodies.extend(body);
        n += 1;
    }
    let mut z = GzEncoder::new(Vec::new(), Compression::new(6));
    let e = |e: std::io::Error| e.to_string();
    z.write_all(format!("{preferred}\t{n}\n{head}").as_bytes()).map_err(e)?;
    z.write_all(&bodies).map_err(e)?;
    z.finish().map_err(e)
}

fn archive_hash(json: &str, name: &str, v: &Version) -> Option<String> {
    let j = Json::parse(json).ok()?;
    let t = j.get("signed")?.get("targets")?.get(&format!("<repo>/package/{name}-{v}.tar.gz"))?;
    let h = t.get("hashes")?.get("sha256")?.str()?;
    (h.len() == 64 && h.bytes().all(|c| c.is_ascii_hexdigit())).then(|| h.to_ascii_lowercase())
}

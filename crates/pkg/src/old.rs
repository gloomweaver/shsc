//! `shsc.mod` and the lockfile of its time, to turn them into the files of today.
use crate::github::{is_commit, Repo};
use crate::lock::{From, Lock, Locked};
use crate::manifest::package_name;
use crate::version::Version;
use crate::yaml::quote;

pub const FILE: &str = "shsc.mod";

/// The same as `shsc.yaml`, with its comments.
pub fn manifest(text: &str) -> Result<String, String> {
    // Lines of the parts, in the order they get in the new file.
    let mut parts: [(&str, Vec<String>); 7] = ["", "source", "extensions", "bins", "dependencies", "flags", ""].map(|p| (p, vec![]));
    let mut notes: Vec<String> = Vec::new();
    let mut name = String::new();
    for (n, l) in text.lines().enumerate() {
        let t = l.trim();
        if let Some(c) = t.strip_prefix("--") {
            notes.push(format!("#{c}"));
            continue;
        }
        let (t, note) = t.split_once(" --").map_or((t, String::new()), |(t, c)| (t.trim_end(), format!(" #{c}")));
        let Some((key, rest)) = t.split_once(char::is_whitespace) else {
            if t.is_empty() {
                continue;
            }
            return Err(format!("{}: `{t}' needs a value", n + 1));
        };
        let rest = rest.trim();
        let (i, lines) = match key {
            "name" => {
                name = rest.into();
                (0, vec![format!("name: {}{note}", quote(rest))])
            }
            "version" => (0, vec![format!("version: {}{note}", quote(rest))]),
            "source" => (1, vec![format!("- {}{note}", quote(rest))]),
            "extensions" => (2, rest.split_whitespace().map(|e| format!("- {e}{note}")).collect()),
            // The name may follow later.
            "main" => (3, vec![format!("- name: \0{note}"), format!("  main: {}", quote(rest))]),
            "require" => {
                let at = rest.find(|c: char| c.is_whitespace() || "<>=^".contains(c)).unwrap_or(rest.len());
                let range = if at == rest.len() { ">=0" } else { rest[at..].trim() };
                (4, vec![format!("{}: {}{note}", quote(&rest[..at]), quote(range))])
            }
            "flag" => {
                let mut w = rest.split_whitespace();
                let p = w.next().unwrap();
                let l: Vec<String> = w.map(|f| format!("{}: {}", quote(&f[1..]), f.starts_with('+'))).collect();
                (5, vec![format!("{p}: {{{}}}{note}", l.join(", "))])
            }
            _ => return Err(format!("{}: unknown word `{key}'", n + 1)),
        };
        parts[i].1.append(&mut notes);
        parts[i].1.extend(lines);
    }
    parts[6].1 = notes;
    let mut out = String::new();
    for (p, l) in parts.iter().filter(|p| !p.1.is_empty()) {
        if !out.is_empty() {
            out.push('\n');
        }
        if !p.is_empty() {
            out.push_str(&format!("{p}:\n"));
        }
        let ind = if p.is_empty() { "" } else { "  " };
        l.iter().for_each(|l| out.push_str(&format!("{ind}{}\n", l.replace('\0', &name))));
    }
    Ok(out)
}

pub fn is_lock(text: &str) -> bool {
    text.lines().find(|l| !l.starts_with("--")).is_some_and(|l| l.starts_with("shsc-lock "))
}

/// Without what the project asks for, so that it is made again, from these versions.
pub fn lock(text: &str) -> Result<Lock, String> {
    let mut l = Lock::default();
    for (n, line) in text.lines().enumerate() {
        let w: Vec<&str> = line.split_whitespace().collect();
        let [kind @ ("hackage" | "github"), name, version, rest @ ..] = &w[..] else { continue };
        let bad = || format!("{}: cannot understand this line", n + 1);
        let get = |k: &str| rest.iter().find_map(|r| r.strip_prefix(k)?.strip_prefix('=')).ok_or_else(bad);
        let hash = |k: &str| get(k).and_then(|h| if h.len() == 64 && h.bytes().all(|c| c.is_ascii_hexdigit()) { Ok(h.to_string()) } else { Err(bad()) });
        let from = if *kind == "hackage" {
            From::Hackage { archive: hash("archive")?, cabal: hash("cabal")?, revision: get("revision")?.parse().map_err(|_| bad())? }
        } else {
            let (repo, _) = Repo::parse(get("repo")?).map_err(|_| bad())?;
            let commit = Some(get("commit")?).filter(|c| is_commit(c)).ok_or_else(bad)?;
            From::Github { repo, at: get("at")?.into(), commit: commit.into(), tree: hash("tree")? }
        };
        let flags = get("flags").unwrap_or("").split(',').filter(|f| f.len() > 1).map(|f| (f[1..].to_string(), f.starts_with('+'))).collect();
        let version = Version::parse(version).filter(|_| package_name(name)).ok_or_else(bad)?;
        l.packages.push(Locked { name: name.to_string(), version, from, flags, deps: vec![] });
    }
    Ok(l)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn converts() {
        let old = "-- my project\nname demo\nmain app/X.hs\nversion 1.10\nsource src\n\n-- for lists\nrequire split ^>=0.2 -- why\nrequire a >=1 && <2\nrequire github.com/a/b v1\nflag split +x -y\n-- end\n";
        let new = "# my project\nname: demo\nversion: \"1.10\"\n\nsource:\n  - src\n\nbins:\n  - name: demo\n    main: app/X.hs\n\ndependencies:\n  # for lists\n  split: ^>=0.2 # why\n  a: \">=1 && <2\"\n  github.com/a/b: v1\n\nflags:\n  split: {x: true, \"y\": false}\n\n# end\n";
        assert_eq!(manifest(old).unwrap(), new);
        let m = crate::manifest::Manifest::parse(std::path::Path::new("/p"), new.into()).unwrap();
        assert_eq!((m.requires.len(), m.version.as_str(), m.flags["split"]["y"]), (3, "1.10", false));
        let h = "a".repeat(64);
        let l = Lock::parse(&format!("-- Written by shsc.\nshsc-lock 1\nfor x\nhackage split 0.2 archive={h} cabal={h} revision=0 tree={h} flags=+x,-y\n")).unwrap();
        assert_eq!((l.packages.len(), l.packages[0].flags["y"], l.fits(&m).is_err()), (1, false, true));
        assert!(Lock::parse("shsc-lock 1\nhackage split 0.2 archive=../../x cabal=x revision=0 tree=x").is_err());
    }
}

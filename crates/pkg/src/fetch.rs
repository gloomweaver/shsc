//! Downloads over HTTPS, with every byte hashed on the way.
use sha2::{Digest, Sha256};
use std::io::{IsTerminal, Read, Write};
use std::sync::OnceLock;
use std::time::Duration;

pub const HACKAGE: &str = "https://hackage.haskell.org";

fn agent() -> &'static ureq::Agent {
    static A: OnceLock<ureq::Agent> = OnceLock::new();
    A.get_or_init(|| {
        ureq::Agent::config_builder()
            .https_only(true)
            .user_agent(concat!("shsc/", env!("CARGO_PKG_VERSION")))
            .timeout_connect(Some(Duration::from_secs(20)))
            .timeout_per_read(Some(Duration::from_secs(60)))
            .build()
            .new_agent()
    })
}

pub fn offline() -> bool {
    std::env::var_os("SHSC_OFFLINE").is_some_and(|v| !v.is_empty() && v != "0")
}

pub fn hex(b: &[u8]) -> String {
    b.iter().map(|b| format!("{b:02x}")).collect()
}

pub fn sha256(b: &[u8]) -> String {
    hex(&Sha256::digest(b))
}

/// Copies `url` to `out` and returns its hash and length. Stops with an error
/// after `limit` bytes, so that no server can fill the disk.
pub fn download(url: &str, accept: &str, limit: u64, out: &mut dyn Write) -> Result<(String, u64), String> {
    if offline() {
        return Err(format!("{url} is needed, but SHSC_OFFLINE is set"));
    }
    let bad = |e: &dyn std::fmt::Display| format!("{url}: {e}");
    let mut tries = 0;
    let mut res = loop {
        match agent().get(url).header("Accept", accept).call() {
            Ok(r) => break r,
            Err(ureq::Error::StatusCode(404)) => return Err(format!("{url}: not found")),
            // Asking again does not help against a clear answer.
            Err(e @ ureq::Error::StatusCode(..=499)) => return Err(bad(&e)),
            Err(e) if tries == 2 => return Err(bad(&e)),
            Err(_) => {
                tries += 1;
                std::thread::sleep(Duration::from_secs(tries));
            }
        }
    };
    let total = res.body().content_length();
    let mut body = res.body_mut().with_config().limit(limit + 1).reader();
    let mut hash = Sha256::new();
    let mut buf = vec![0; 1 << 16];
    let (mut n, mut shown) = (0u64, 0);
    let show = std::io::stderr().is_terminal() && total.is_some_and(|t| t > 4 << 20);
    loop {
        let k = body.read(&mut buf).map_err(|e| bad(&e))?;
        if k == 0 {
            break;
        }
        n += k as u64;
        if n > limit {
            return Err(bad(&format!("larger than the allowed {limit} bytes")));
        }
        hash.update(&buf[..k]);
        out.write_all(&buf[..k]).map_err(|e| format!("cannot store {url}: {e}"))?;
        if show && n >> 20 != shown {
            shown = n >> 20;
            eprint!("\r  {shown} of {} MB", total.unwrap() >> 20);
        }
    }
    if show {
        eprint!("\r\x1b[K");
    }
    if total.is_some_and(|t| t != n) {
        return Err(bad(&"the connection ended early"));
    }
    Ok((hex(&hash.finalize()), n))
}

pub fn get(url: &str, accept: &str, limit: u64) -> Result<Vec<u8>, String> {
    let mut v = Vec::new();
    download(url, accept, limit, &mut v)?;
    Ok(v)
}

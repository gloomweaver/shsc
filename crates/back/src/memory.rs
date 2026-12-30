//! How much memory there is for the programs that a build starts.
use std::path::Path;

/// Gives what was freed back to the system, which the allocator may keep otherwise.
pub fn give_back() {
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    {
        extern "C" {
            fn malloc_trim(pad: usize) -> i32;
        }
        // It may be called at any time.
        unsafe { malloc_trim(0) };
    }
}

/// Bytes that can be used now, about; within the limits of the process's control groups.
pub fn available() -> usize {
    let read = |p: &str| std::fs::read_to_string(p).ok();
    let Some(info) = read("/proc/meminfo") else { return installed() };
    let free = field(&info, "MemAvailable:").map_or(usize::MAX, |kb| kb << 10);
    let group = read("/proc/self/cgroup").and_then(|s| Some(s.lines().find_map(|l| l.strip_prefix("0::"))?.to_string()));
    let mut free = free;
    for d in Path::new(group.as_deref().unwrap_or("/")).ancestors() {
        let file = |n: &str| read(&format!("/sys/fs/cgroup{}/{n}", d.display()));
        let number = |n: &str| file(n)?.trim().parse::<usize>().ok();
        if let (Some(max), Some(now)) = (number("memory.max"), number("memory.current")) {
            // Files that are only cached make room.
            let cached = file("memory.stat").and_then(|s| field(&s, "inactive_file")).unwrap_or(0);
            free = free.min(max.saturating_sub(now.saturating_sub(cached)));
        }
    }
    free
}
fn field(s: &str, name: &str) -> Option<usize> {
    s.lines().find_map(|l| l.strip_prefix(name)?.split_whitespace().next()?.parse().ok())
}
/// macOS moves what is not used out of the way, so half of all memory is a fair guess.
fn installed() -> usize {
    let out = std::process::Command::new("sysctl").args(["-n", "hw.memsize"]).output().ok();
    let n = out.and_then(|o| String::from_utf8_lossy(&o.stdout).trim().parse::<usize>().ok());
    n.map_or(usize::MAX, |n| n / 2)
}

//! Tells the collector which words of a stack frame are dead.
//!
//! clang leaves words in its frames that nothing is written to, and does not
//! clear those it no longer needs. Either may point to the start of a long lazy
//! list, which would then stay alive. So this reads clang's assembly for
//! AArch64, finds out which words of the frame are still read after each call,
//! and adds a table (`hs_frames`): the return address, and a bit for each word
//! below the frame pointer that is not needed.
//!
//! A function that does anything unexpected with its frame gets no entries. The
//! collector then takes all of its frame seriously, as with any other C code.
use std::collections::HashMap;
use std::fmt::Write;

/// Labels that end up in no symbol table. Those for macOS must be known to the
/// linker, as another section refers to them.
const LOCAL: &str = if cfg!(target_os = "macos") { "l" } else { ".L" };
const SECTION: &str =
    if cfg!(target_os = "macos") { "__DATA,__hs_frames,regular,live_support" } else { "hs_frames,\"a\",@progbits" };

/// How functions return. Processors predict where `ret` goes from the last few dozen
/// calls. Lazy evaluation is often nested deeper than that, and then every return is
/// a wrong guess. The prediction of other jumps has no such limit.
const RETURN: &str = "\tbr\tx30";

pub fn annotate(asm: &str) -> String {
    let mut o = String::with_capacity(asm.len() + asm.len() / 8);
    let mut table = String::new();
    let mut calls = 0;
    let lines: Vec<&str> = asm.lines().collect();
    let mut i = 0;
    while i < lines.len() {
        // A function is what lies between its label and its size.
        let is_start = lines[i].strip_suffix(':').or(lines[i].split_once(": ").map(|l| l.0));
        let name = is_start.filter(|n| !n.starts_with(['.', '\t', ' ', '/', ';', 'L', 'l']));
        let end = name.and_then(|n| {
            let last = format!("\t.size\t{n}, ");
            // For macOS there is only a comment.
            let is_last = |l: &&str| l.starts_with(&last) || l.trim_start() == "; -- End function";
            lines[i..].iter().take_while(|l| !l.starts_with("\t.section")).position(is_last)
        });
        let Some(end) = end else {
            o.push_str(lines[i]);
            o.push('\n');
            i += 1;
            continue;
        };
        let body = &lines[i..i + end];
        let mut dead = dead_words(body).unwrap_or_default().into_iter().peekable();
        for (k, l) in body.iter().enumerate() {
            o.push_str(if *l == "\tret" { RETURN } else { l });
            o.push('\n');
            if let Some((_, d)) = dead.next_if(|d| d.0 == k) {
                if cfg!(target_os = "macos") {
                    // Or the linker takes what follows for a function of its own,
                    // which it may remove or put elsewhere.
                    writeln!(o, "\t.alt_entry\tlhs_r{calls}").unwrap();
                }
                writeln!(o, "{LOCAL}hs_r{calls}:").unwrap();
                // Most frames are small. What does not fit follows by itself.
                match d >> 31 {
                    0 => writeln!(table, "\t.long\t{LOCAL}hs_r{calls} - .\n\t.long\t{d:#x}"),
                    _ => writeln!(table, "\t.long\t{LOCAL}hs_r{calls} - .\n\t.long\t0x80000000\n\t.quad\t{d:#x}"),
                }
                .unwrap();
                calls += 1;
            }
        }
        i += end;
    }
    // The linker puts those of all files together, and names both ends.
    writeln!(o, "\t.section\t{SECTION}\n\t.p2align\t3\n{table}").unwrap();
    o
}

#[derive(Default)]
struct Insn<'a> {
    reads: u64,
    writes: u64,
    label: Option<&'a str>,
    target: Option<&'a str>,
    /// Does not go on to the next one.
    stops: bool,
    /// Goes to any label.
    anywhere: bool,
    call: bool,
}

/// For each call that has any: its line, and the words that are not needed.
fn dead_words(body: &[&str]) -> Option<Vec<(usize, u64)>> {
    // Size of the frame, without the saved frame pointer and return address.
    let size = body.iter().find_map(|l| l.strip_prefix("\tsub\tsp, sp, #"))?;
    let size = number(size.split("//").next()?.split(';').next()?.trim())? - 16;
    if !(0..=64 * 8).contains(&size) {
        return None;
    }
    let tables = body.iter().any(|l| l.contains("LJTI"));
    let mut insns = Vec::with_capacity(body.len());
    for l in body {
        insns.push(insn(l, size, tables)?);
    }
    // What is needed at each label.
    let mut needed: HashMap<&str, u64> = HashMap::new();
    let mut found = Vec::new();
    loop {
        let mut changed = false;
        let mut live = 0;
        found.clear();
        for (k, x) in insns.iter().enumerate().rev() {
            if x.stops {
                live = 0;
            }
            if let Some(t) = x.target {
                live |= needed.get(t).copied().unwrap_or(0);
            }
            if x.anywhere {
                live |= needed.values().fold(0, |a, b| a | b);
            }
            if x.call {
                found.push((k, live));
            }
            live = live & !x.writes | x.reads;
            if let Some(l) = x.label {
                changed |= needed.insert(l, live).unwrap_or(0) != live;
            }
        }
        if !changed {
            break;
        }
    }
    let all = if size == 512 { !0 } else { (1u64 << (size / 8)) - 1 };
    Some(found.into_iter().rev().map(|(k, live)| (k, all & !live)).filter(|c| c.1 != 0).collect())
}

fn number(s: &str) -> Option<i64> {
    match s.strip_prefix("0x") {
        Some(h) => i64::from_str_radix(h, 16).ok(),
        None => s.parse().ok(),
    }
}

/// `None` if it is not understood. `size` is the distance from the stack pointer
/// to the frame pointer.
fn insn<'a>(line: &'a str, size: i64, tables: bool) -> Option<Insn<'a>> {
    let mut x = Insn::default();
    let l = line.split("//").next()?.split(';').next()?.trim_end();
    if let Some(l) = l.strip_suffix(':') {
        x.label = Some(l);
        return Some(x);
    }
    let l = l.trim_start();
    if l.is_empty() || l.starts_with('.') {
        return Some(x);
    }
    let (op, args) = l.split_once('\t').unwrap_or((l, ""));
    match op {
        "bl" | "blr" => x.call = true,
        "ret" | "brk" => x.stops = true,
        "br" => (x.stops, x.anywhere) = (true, tables),
        _ if op == "b" || op.starts_with("b.") || matches!(op, "cbz" | "cbnz" | "tbz" | "tbnz") => {
            x.stops = op == "b";
            x.target = args.rsplit([' ', '\t']).next().filter(|t| t.starts_with(".L") || t.starts_with('L'));
        }
        _ => {}
    }
    let words = |s: &str, r: &str| s.split(|c: char| !c.is_ascii_alphanumeric()).any(|w| w == r);
    if !words(args, "sp") && !words(args, "x29") && !words(args, "w29") && !words(args, "wsp") {
        return Some(x);
    }
    // Making and removing the frame.
    let saves = size;
    let made = [format!("sp, sp, #{}", size + 16), format!("x29, x30, [sp, #{saves}]"), format!("x29, sp, #{saves}")];
    if made.iter().any(|m| m == args) && matches!(op, "sub" | "add" | "stp" | "ldp") {
        return Some(x);
    }
    // With an empty one, there is nothing to number.
    if size == 0 && matches!(args, "x29, x30, [sp]" | "x29, sp") {
        return Some(x);
    }
    // Anything else has to be a plain access.
    let (regs, at) = args.split_once(", [")?;
    let at = at.strip_suffix(']')?;
    if words(regs, "sp") || words(regs, "x29") {
        return None;
    }
    let (base, off) = at.split_once(", #").unwrap_or((at, "0"));
    let off = match base {
        "sp" => number(off)? - size,
        "x29" => number(off)?,
        _ => return None,
    };
    let (load, each) = match op {
        "ldr" | "ldur" | "ldp" | "str" | "stur" | "stp" => (
            op.starts_with('l'),
            match regs.as_bytes()[0] {
                b'x' | b'd' => 8,
                b'w' | b's' => 4,
                b'q' => 16,
                b'h' => 2,
                b'b' => 1,
                _ => return None,
            },
        ),
        "ldrb" | "ldurb" | "ldrsb" | "ldursb" => (true, 1),
        "ldrh" | "ldurh" | "ldrsh" | "ldursh" => (true, 2),
        "ldrsw" | "ldursw" => (true, 4),
        "strb" | "sturb" => (false, 1),
        "strh" | "sturh" => (false, 2),
        _ => return None,
    };
    let bytes = each * regs.split(", ").count() as i64;
    if off >= 0 || off + bytes > 0 || off < -size {
        return None;
    }
    // Word 0 is just below the frame pointer.
    let mut at = off;
    while at < off + bytes {
        let word = at.div_euclid(8);
        let bit = 1u64 << (-word - 1);
        if load {
            x.reads |= bit;
        } else if off <= word * 8 && off + bytes >= word * 8 + 8 {
            x.writes |= bit;
        }
        at = word * 8 + 8;
    }
    Some(x)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dead_after_last_read() {
        let asm = "f:\n\tsub\tsp, sp, #48\n\tstp\tx29, x30, [sp, #32]             // 16-byte Folded Spill\n\tadd\tx29, sp, #32\n\
                   \tstr\tx20, [sp, #8]\n\tstur\tx21, [x29, #-8]\n\tbl\tg\n\tldr\tx0, [sp, #8]\n\tcbz\tx0, .LBB0_2\n\tbl\tg\n\
                   .LBB0_2:\n\tldur\tx1, [x29, #-8]\n\tbl\tg\n\tldp\tx29, x30, [sp, #32]\n\tadd\tsp, sp, #48\n\tret\n";
        let body: Vec<&str> = asm.lines().collect();
        // From the frame pointer down: x21, a hole, x20, a hole.
        assert_eq!(dead_words(&body), Some(vec![(6, 0b1010), (9, 0b1110), (12, 0b1111)]));
    }

    #[test]
    fn address_of_the_frame_escapes() {
        let body = ["f:", "\tsub\tsp, sp, #48", "\tadd\tx0, sp, #8", "\tbl\tg", "\tret"];
        assert_eq!(dead_words(&body), None);
    }
}

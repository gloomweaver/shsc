//! The C parts of a package: what a `configure` script would find out, `.hsc`
//! files, and C sources.
//!
//! No script of the package runs here, and no program made from it. clang
//! compiles questions, and the answers are read from its messages and from the
//! data of object files.
use super::{cache, clang, hash, stamp, Res};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicU32, Ordering};

#[derive(Clone, Default, Debug)]
pub struct Parts {
    pub name: String,
    pub version: String,
    /// `-D`, `-U` and the like.
    pub flags: Vec<String>,
    pub includes: Vec<PathBuf>,
    /// Relative ones start at `dir`.
    pub sources: Vec<PathBuf>,
    pub dir: PathBuf,
    /// Templates of headers, such as `HsUnixConfig.h.in`, and the headers.
    pub templates: Vec<(PathBuf, PathBuf)>,
    /// Of macOS, to link with.
    pub frameworks: Vec<String>,
}

/// Where the headers of a package's templates go.
pub fn place(dir: &Path) -> PathBuf {
    cache().join("config").join(hash(&[include_str!("parts.rs"), &dir.display().to_string()]))
}

const FFI: &str = "\
#ifndef HSFFI_H
#define HSFFI_H
#include <stdint.h>
#include <float.h>
#include \"MachDeps.h\"
#ifdef __cplusplus
extern \"C\" {
#endif
typedef uint32_t HsChar;
typedef int64_t HsInt;
typedef int8_t HsInt8;
typedef int16_t HsInt16;
typedef int32_t HsInt32;
typedef int64_t HsInt64;
typedef uint64_t HsWord;
typedef uint8_t HsWord8;
typedef uint16_t HsWord16;
typedef uint32_t HsWord32;
typedef uint64_t HsWord64;
typedef float HsFloat;
typedef double HsDouble;
typedef int8_t HsBool;
typedef void *HsPtr;
typedef void (*HsFunPtr)(void);
typedef void *HsStablePtr;
#define HS_CHAR_MIN 0
#define HS_CHAR_MAX 0x10FFFF
#define HS_BOOL_FALSE 0
#define HS_BOOL_TRUE 1
#define HS_INT_MIN INT64_MIN
#define HS_INT_MAX INT64_MAX
#define HS_WORD_MAX UINT64_MAX
extern void hs_init(int *argc, char **argv[]);
extern void hs_exit(void);
extern void hs_perform_gc(void);
extern void hs_free_stable_ptr(HsStablePtr p);
extern void hs_free_fun_ptr(HsFunPtr p);
#ifdef __cplusplus
}
#endif
#endif
";
/// Which Haskell types those of `Foreign.C.Types` and `System.Posix.Types` have inside.
const BASE: &str = "\
#if defined(aarch64_HOST_ARCH) && !defined(darwin_HOST_OS)
#define HTYPE_CHAR Word8
#else
#define HTYPE_CHAR Int8
#endif
#define HTYPE_SIGNED_CHAR Int8
#define HTYPE_UNSIGNED_CHAR Word8
#define HTYPE_SHORT Int16
#define HTYPE_UNSIGNED_SHORT Word16
#define HTYPE_INT Int32
#define HTYPE_UNSIGNED_INT Word32
#define HTYPE_LONG Int64
#define HTYPE_UNSIGNED_LONG Word64
#define HTYPE_LONG_LONG Int64
#define HTYPE_UNSIGNED_LONG_LONG Word64
#define HTYPE_BOOL Word8
#define HTYPE_FLOAT Float
#define HTYPE_DOUBLE Double
#define HTYPE_PTRDIFF_T Int64
#define HTYPE_SIZE_T Word64
#if defined(aarch64_HOST_ARCH) && !defined(darwin_HOST_OS)
#define HTYPE_WCHAR_T Word32
#else
#define HTYPE_WCHAR_T Int32
#endif
#define HTYPE_SIG_ATOMIC_T Int32
#define HTYPE_CLOCK_T Int64
#define HTYPE_TIME_T Int64
#define HTYPE_USECONDS_T Word32
#define HTYPE_SUSECONDS_T Int64
#define HTYPE_INTPTR_T Int64
#define HTYPE_UINTPTR_T Word64
#define HTYPE_INTMAX_T Int64
#define HTYPE_UINTMAX_T Word64
#define HTYPE_DEV_T Word64
#define HTYPE_INO_T Word64
#define HTYPE_MODE_T Word32
#define HTYPE_OFF_T Int64
#define HTYPE_PID_T Int32
#define HTYPE_SSIZE_T Int64
#define HTYPE_GID_T Word32
#ifdef x86_64_HOST_ARCH
#define HTYPE_NLINK_T Word64
#else
#define HTYPE_NLINK_T Word32
#endif
#define HTYPE_UID_T Word32
#define HTYPE_CC_T Word8
#define HTYPE_SPEED_T Word32
#define HTYPE_TCFLAG_T Word32
#define HTYPE_RLIM_T Word64
#ifdef x86_64_HOST_ARCH
#define HTYPE_BLKSIZE_T Int64
#else
#define HTYPE_BLKSIZE_T Int32
#endif
#define HTYPE_BLKCNT_T Int64
#define HTYPE_CLOCKID_T Int32
#define HTYPE_FSBLKCNT_T Word64
#define HTYPE_FSFILCNT_T Word64
#define HTYPE_ID_T Word32
#define HTYPE_KEY_T Int32
#define HTYPE_SOCKLEN_T Word32
#define HTYPE_NFDS_T Word64
";
const RTS: &str = "\
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>
#include <unistd.h>
#include \"HsFFI.h\"
#include \"rts/Signals.h\"
typedef int64_t StgInt;
typedef uint64_t StgWord;
typedef uint8_t StgWord8;
typedef uint16_t StgWord16;
typedef uint32_t StgWord32;
typedef uint64_t StgWord64;
typedef double StgDouble;
typedef float StgFloat;
typedef uint32_t StgHalfWord;
typedef int32_t StgHalfInt;
typedef void (*StgFunPtr)(void);
typedef StgWord8 StgBool;
typedef int64_t StgInt64;
typedef StgWord *StgPtr;
typedef struct StgInfoTable_ {
    StgFunPtr entry;
#ifdef PROFILING
    struct { char *closure_type, *closure_desc; } prof;
#endif
    union {
        struct { StgHalfWord ptrs, nptrs; } payload;
        StgWord bitmap, selector_offset;
    } layout;
    StgHalfWord type;
    StgHalfInt srt;
    StgWord8 code[];
} StgInfoTable;
/* What modules that look into the heap of ghc read. Nothing here has this form. */
typedef struct CostCentre_ {
    StgInt ccID;
    char *label, *module, *srcloc;
    StgWord64 mem_alloc;
    StgWord time_ticks;
    StgBool is_caf;
    struct CostCentre_ *link;
} CostCentre;
typedef struct CostCentreStack_ {
    StgInt ccsID;
    CostCentre *cc;
    struct CostCentreStack_ *prevStack;
    struct IndexTable_ *indexTable;
    struct CostCentreStack_ *root;
    StgWord depth;
    StgWord64 scc_count;
    StgWord selected, time_ticks;
    StgWord64 mem_alloc, inherited_alloc;
    StgWord inherited_ticks;
} CostCentreStack;
typedef struct IndexTable_ {
    CostCentre *cc;
    CostCentreStack *ccs;
    struct IndexTable_ *next;
    bool back_edge;
} IndexTable;
typedef struct {
    const StgInfoTable *info;
#ifdef PROFILING
    struct { CostCentreStack *ccs; StgWord hp; } prof;
#endif
} StgHeader;
typedef struct StgStack_ {
    StgHeader header;
    StgWord32 stack_size;
    StgWord8 dirty, marking;
    StgPtr sp;
    StgWord stack[];
} StgStack;
typedef struct StgTSO_ {
    StgHeader header;
    struct StgTSO_ *_link, *global_link;
    struct StgStack_ *stackobj;
    StgWord16 what_next;
    StgWord32 flags, why_blocked;
    StgWord block_info;
    StgWord64 id;
    StgWord32 saved_errno, dirty;
    void *bound, *cap, *trec, *label, *blocked_exceptions, *bq;
    StgInt64 alloc_limit;
    StgWord32 tot_stack_size;
#ifdef PROFILING
    struct { CostCentreStack *cccs; } prof;
#endif
} StgTSO;
#define ThreadRunGHC 1
#define ThreadInterpret 2
#define ThreadKilled 3
#define ThreadComplete 4
#define NotBlocked 0
#define BlockedOnMVar 1
#define BlockedOnBlackHole 2
#define BlockedOnRead 3
#define BlockedOnWrite 4
#define BlockedOnDelay 5
#define BlockedOnSTM 6
#define BlockedOnDoProc 7
#define BlockedOnCCall 10
#define BlockedOnCCall_Interruptible 11
#define BlockedOnMsgThrowTo 12
#define ThreadMigrating 13
#define BlockedOnMVarRead 14
#define TSO_LOCKED 2
#define TSO_BLOCKEX 4
#define TSO_INTERRUPTIBLE 8
#define TSO_STOPPED_ON_BREAKPOINT 16
#define TSO_MARKED 64
#define TSO_SQUEEZED 128
#define TSO_ALLOC_LIMIT 256
#define TSO_STOP_NEXT_BREAKPOINT 512
#define TSO_STOP_AFTER_RETURN 1024
/* Settings of the collector of ghc: they can be set, and change nothing. */
#define NO_GC_STATS 0
#define COLLECT_GC_STATS 1
#define ONELINE_GC_STATS 2
#define SUMMARY_GC_STATS 3
#define VERBOSE_GC_STATS 4
#define BLOCK_SIZE 4096
static struct {
    struct { StgWord32 giveStats, maxHeapSize, heapSizeSuggestion, minAllocAreaSize; } GcFlags;
} RtsFlags __attribute__((unused));
static bool keepCAFs __attribute__((unused));
static void __attribute__((unused)) setKeepCAFs(void) { keepCAFs = true; }
#ifdef __cplusplus
extern \"C\" {
#endif
void blockUserSignals(void);
void unblockUserSignals(void);
void stopTimer(void);
void startTimer(void);
int rtsSupportsBoundThreads(void);
void errorBelch(const char *s, ...);
#define barf(...) (errorBelch(__VA_ARGS__), abort())
#define rtsBool bool
#ifdef __cplusplus
}
#endif
";
const DERIVED: &str = "#include \"MachDeps.h\"\n#define OFFSET_StgTSO_cccs (offsetof(struct StgTSO_, prof.cccs) - sizeof(StgHeader))\n";
const SIGNALS: &str = "\
#define STG_SIG_DFL (-1)
#define STG_SIG_IGN (-2)
#define STG_SIG_ERR (-3)
#define STG_SIG_HAN (-4)
#define STG_SIG_RST (-5)
#if defined(__STDC__) && !defined(HS_RTS_SIGNALS)
#define HS_RTS_SIGNALS
int stg_sig_install(int, int, void *);
extern HsInt nocldstop;
#endif
";
const MACH: &str = "\
#define SIZEOF_HSCHAR 4
#define ALIGNMENT_HSCHAR 4
#define SIZEOF_HSINT 8
#define ALIGNMENT_HSINT 8
#define SIZEOF_HSWORD 8
#define ALIGNMENT_HSWORD 8
#define SIZEOF_HSDOUBLE 8
#define ALIGNMENT_HSDOUBLE 8
#define SIZEOF_HSFLOAT 4
#define ALIGNMENT_HSFLOAT 4
#define SIZEOF_HSPTR 8
#define ALIGNMENT_HSPTR 8
#define SIZEOF_HSFUNPTR 8
#define ALIGNMENT_HSFUNPTR 8
#define SIZEOF_HSSTABLEPTR 8
#define ALIGNMENT_HSSTABLEPTR 8
#define SIZEOF_INT8 1
#define ALIGNMENT_INT8 1
#define SIZEOF_WORD8 1
#define ALIGNMENT_WORD8 1
#define SIZEOF_INT16 2
#define ALIGNMENT_INT16 2
#define SIZEOF_WORD16 2
#define ALIGNMENT_WORD16 2
#define SIZEOF_INT32 4
#define ALIGNMENT_INT32 4
#define SIZEOF_WORD32 4
#define ALIGNMENT_WORD32 4
#define SIZEOF_INT64 8
#define ALIGNMENT_INT64 8
#define SIZEOF_WORD64 8
#define ALIGNMENT_WORD64 8
#define WORD_SIZE_IN_BITS 64
#define WORD_SIZE_IN_BITS_FLOAT 64
#define TAG_BITS 3
#define SIZEOF_VOID_P 8
#define SIZEOF_CHAR 1
#define SIZEOF_SHORT 2
#define SIZEOF_INT 4
#define SIZEOF_LONG 8
#define SIZEOF_LONG_LONG 8
#define SIZEOF_FLOAT 4
#define SIZEOF_DOUBLE 8
";

fn err(p: &Path, e: std::io::Error) -> String {
    format!("{}: {e}", p.display())
}
fn write(p: &Path, text: &[u8]) -> Res<()> {
    static N: AtomicU32 = AtomicU32::new(0);
    let dir = p.parent().unwrap();
    std::fs::create_dir_all(dir).map_err(|e| err(dir, e))?;
    let tmp = dir.join(format!(".{}-{}", std::process::id(), N.fetch_add(1, Ordering::Relaxed)));
    std::fs::write(&tmp, text).map_err(|e| err(&tmp, e))?;
    std::fs::rename(&tmp, p).map_err(|e| err(p, e))
}

/// The headers that come with GHC.
pub fn own_headers() -> Res<PathBuf> {
    let dir = cache().join("include").join(hash(&[include_str!("parts.rs")]));
    if !dir.join("done").is_file() {
        for (n, t) in [("HsFFI.h", FFI), ("Rts.h", RTS), ("rts/Signals.h", SIGNALS), ("rts/Types.h", ""), ("MachDeps.h", MACH), ("ghcautoconf.h", MACH), ("DerivedConstants.h", DERIVED), ("ghcplatform.h", ""), ("ghcconfig.h", MACH), ("ghcversion.h", ""), ("HsBaseConfig.h", BASE), ("done", "")] {
            write(&dir.join(n), t.as_bytes())?;
        }
    }
    Ok(dir)
}

impl Parts {
    fn all_flags(&self) -> Res<Vec<String>> {
        let os = if cfg!(target_os = "macos") { "darwin" } else { "linux" };
        let arch = if cfg!(target_arch = "aarch64") { "aarch64" } else { "x86_64" };
        let mut f = vec!["-D__GLASGOW_HASKELL__=910".into(), format!("-D{os}_HOST_OS=1"), format!("-D{arch}_HOST_ARCH=1")];
        f.extend(self.flags.iter().cloned());
        // `unix' has a question about what is in this header, but none about the header.
        if !self.templates.is_empty() {
            f.push("-DHAVE_DLFCN_H=1".into());
        }
        for d in &self.includes {
            f.push(format!("-I{}", std::path::absolute(d).unwrap_or(d.clone()).display()));
        }
        f.push(format!("-I{}", own_headers()?.display()));
        // GHC brings `ffi.h`, so packages expect to find it. Apple has it in a folder of its own.
        if cfg!(target_os = "macos") {
            f.push("-iwithsysroot/usr/include/ffi".into());
        }
        Ok(f)
    }

    /// Writes the headers of the templates that are not there yet.
    pub fn configure(&self) -> Res<()> {
        for (t, h) in self.templates.iter().filter(|(t, h)| !h.is_file() && t.is_file()) {
            let text = std::fs::read(t).map_err(|e| err(t, e))?;
            write(h, config(&String::from_utf8_lossy(&text), self)?.as_bytes())?;
        }
        Ok(())
    }

    /// The Haskell file that a `.hsc` file stands for.
    pub fn haskell(&self, file: &Path, make: bool) -> Res<PathBuf> {
        let src = std::fs::read(file).map_err(|e| err(file, e))?;
        let src = String::from_utf8(src).map_err(|_| format!("{}: error: the file is not UTF-8", file.display()))?;
        let mut flags = self.all_flags()?;
        if let Some(d) = file.parent() {
            flags.push(format!("-I{}", std::path::absolute(d).unwrap_or(d.into()).display()));
        }
        if cfg!(target_os = "linux") && !flags.iter().any(|f| f.starts_with("-D_GNU_SOURCE")) {
            flags.push("-D_GNU_SOURCE".into());
        }
        flags.retain(|f| !f.starts_with("-std=") || !f.contains("++"));
        let clang = clang()?;
        let key = hash(&[include_str!("parts.rs"), &file.display().to_string(), &src, &flags.join("\0"), &self.headers(), &stamp(&clang)]);
        let out = cache().join("hsc").join(key).join(file.with_extension("hs").file_name().unwrap());
        if !out.is_file() {
            if !make {
                return Err(format!("{}: error: `shsc build' has to turn this file into Haskell first", file.display()));
            }
            self.configure()?;
            write(&out, hsc(&clang, &flags, file, &src)?.as_bytes())?;
        }
        Ok(out)
    }

    /// Changes when a header of the package does. Those in the store never do.
    fn headers(&self) -> String {
        fn go(d: &Path, deep: u32, out: &mut Vec<String>) {
            for e in std::fs::read_dir(d).into_iter().flatten().flatten() {
                let p = e.path();
                if p.is_dir() {
                    if deep > 0 && !e.file_name().to_string_lossy().starts_with('.') {
                        go(&p, deep - 1, out);
                    }
                } else if p.extension().is_some_and(|x| ["h", "hpp", "inc", "in"].iter().any(|y| x == *y)) {
                    out.push(format!("{} {}", p.display(), stamp(&p)));
                }
            }
        }
        let mut l = Vec::new();
        self.includes.iter().filter(|d| !d.components().any(|c| c.as_os_str() == ".shsc")).for_each(|d| go(d, 4, &mut l));
        l.sort();
        l.dedup();
        l.join("\n")
    }

    /// Compiles the functions between `capi` imports and C: headers, and definitions.
    pub fn capi(&self, headers: &[&str], text: &str) -> Res<PathBuf> {
        self.configure()?;
        let clang = clang()?;
        let mut flags = self.all_flags()?;
        flags.retain(|f| !f.starts_with("-std=") || !f.contains("++"));
        flags.extend(["-O2", "-w", "-fPIC", "-ffunction-sections"].map(String::from));
        if cfg!(target_os = "linux") && !flags.iter().any(|f| f.starts_with("-D_GNU_SOURCE")) {
            flags.push("-D_GNU_SOURCE".into());
        }
        let src: String = ["stdint.h", "HsFFI.h"].iter().chain(headers).map(|h| format!("#include \"{h}\"\n")).chain([text.to_string()]).collect();
        let dir = cache().join("capi").join(hash(&[&src, &flags.join("\0"), &self.headers(), &stamp(&clang)]));
        let out = dir.join("capi.o");
        if !out.is_file() {
            std::fs::create_dir_all(&dir).map_err(|e| err(&dir, e))?;
            let file = dir.join("capi.c");
            write(&file, src.as_bytes())?;
            let tmp = dir.join(format!("{}.o", std::process::id()));
            let o = Command::new(&clang).args(&flags).arg("-c").arg("-o").arg(&tmp).arg(&file).stdin(Stdio::null()).output().map_err(|e| format!("cannot run {}: {e}", clang.display()))?;
            if !o.status.success() {
                let e = String::from_utf8_lossy(&o.stderr);
                return Err(format!("error: C does not accept what `foreign import capi' asks for:\n{}", e.lines().take(12).collect::<Vec<_>>().join("\n")));
            }
            std::fs::rename(&tmp, &out).map_err(|e| err(&out, e))?;
        }
        Ok(out)
    }

    /// The compiled C sources, and whether some are C++.
    pub fn archive(&self) -> Res<Option<(PathBuf, bool)>> {
        let known = |p: &&PathBuf| p.extension().is_some_and(|x| ["c", "cc", "cpp", "cxx", "S", "s"].iter().any(|y| x == *y));
        let files: Vec<PathBuf> = self.sources.iter().filter(known).map(|f| self.dir.join(f)).collect();
        if files.is_empty() {
            return Ok(None);
        }
        self.configure()?;
        let clang = clang()?;
        let cxx = |f: &Path| f.extension().is_some_and(|x| ["cc", "cpp", "cxx"].iter().any(|y| x == *y));
        let mut flags = self.all_flags()?;
        flags.extend(["-O2", "-w", "-fPIC", "-ffunction-sections", "-fdata-sections"].map(String::from));
        let stamps: Vec<String> = files.iter().map(|f| format!("{} {}", f.display(), stamp(f))).collect();
        let key = hash(&[&stamps.join("\n"), &flags.join("\0"), &self.headers(), &stamp(&clang)]);
        let dir = cache().join("lib").join(key);
        let lib = dir.join(format!("lib{}.a", self.name));
        let any_cxx = files.iter().any(|f| cxx(f));
        if lib.is_file() {
            return Ok(Some((lib, any_cxx)));
        }
        std::fs::create_dir_all(&dir).map_err(|e| err(&dir, e))?;
        let me = std::process::id();
        let objects: Vec<PathBuf> = (0..files.len()).map(|i| dir.join(format!("{me}-{i}.o"))).collect();
        let next = AtomicU32::new(0);
        let work = || -> Res<()> {
            loop {
                let i = next.fetch_add(1, Ordering::Relaxed) as usize;
                let Some(f) = files.get(i) else { return Ok(()) };
                let mut c = Command::new(&clang);
                // C++ of this kind relies on the standard that its flags name.
                c.args(flags.iter().filter(|x| !x.starts_with("-std=") || x.contains("++") == cxx(f)));
                c.current_dir(&self.dir).arg("-c").arg("-o").arg(&objects[i]).arg(f);
                let o = c.stdin(Stdio::null()).output().map_err(|e| format!("cannot run {}: {e}", clang.display()))?;
                if !o.status.success() {
                    let e = String::from_utf8_lossy(&o.stderr);
                    return Err(format!("{}: error: C code of this package does not compile:\n{}", f.display(), e.lines().take(12).collect::<Vec<_>>().join("\n")));
                }
            }
        };
        let n = std::thread::available_parallelism().map_or(2, |n| n.get()).min(files.len());
        let done: Res<Vec<()>> = std::thread::scope(|s| (0..n).map(|_| s.spawn(work)).collect::<Vec<_>>().into_iter().map(|t| t.join().unwrap()).collect());
        let made = done.and_then(|_| {
            let tmp = dir.join(format!("{me}.a"));
            let o = Command::new("ar").arg("rcs").arg(&tmp).args(&objects).output().map_err(|e| format!("cannot run ar: {e}"))?;
            if !o.status.success() {
                return Err(format!("ar failed:\n{}", String::from_utf8_lossy(&o.stderr)));
            }
            std::fs::rename(&tmp, &lib).map_err(|e| err(&lib, e))
        });
        objects.iter().for_each(|o| drop(std::fs::remove_file(o)));
        made.map(|()| Some((lib, any_cxx)))
    }
}

// ----- questions to the compiler -----

/// Compiles without a result and gives the lines with errors.
fn wrong(clang: &Path, flags: &[String], src: &str) -> Res<Vec<usize>> {
    let (_, e, _) = super::run(clang, flags, &["-fsyntax-only", "-ferror-limit=0"], src)?;
    if let Some(l) = e.lines().find(|l| l.contains("fatal error")) {
        return Err(l.to_string());
    }
    Ok(e.lines().filter(|l| l.contains("error:")).filter_map(|l| l.strip_prefix("<stdin>:")?.split(':').next()?.parse().ok()).collect())
}

/// Starts each answer in the object file. It is written in two parts, so that
/// it is not in the text of the source.
const MARK: [u8; 8] = *b"\x01sHsC\x02\x03\x04";
const HEAD: &str = "\
#define SHSC_MARK {1,'s','H','s','C',2,3,4}
#define SHSC_NUM(n, e) const struct __attribute__((packed)) { unsigned char m[8]; unsigned i, k; unsigned long long v; } __attribute__((used, aligned(8))) shsc_a_##n = {SHSC_MARK, n, ((e) < 0) ? 1 : 0, (unsigned long long)(e)};
#define SHSC_STR(n, e) const struct __attribute__((packed)) { unsigned char m[8]; unsigned i, k; unsigned long long v; char s[sizeof(e)]; } __attribute__((used, aligned(8))) shsc_a_##n = {SHSC_MARK, n, 2, sizeof(e) - 1, e};
#define SHSC_REAL(t) ((t)(int)(t)1.4 != (t)1.4)
#define SHSC_TYPE(n, t) const struct __attribute__((packed)) { unsigned char m[8]; unsigned i, k; unsigned long long v; } __attribute__((used, aligned(8))) shsc_a_##n = {SHSC_MARK, n, SHSC_REAL(t) ? 5 : (t)-1 < (t)0 ? 3 : 4, sizeof(t)};
#define SHSC_HERE(n) SHSC_NUM(n, 0)
";

#[derive(Clone, Debug)]
enum Answer {
    Number(String),
    Text(Vec<u8>),
}

fn answers(clang: &Path, flags: &[String], src: &str, n: usize) -> Res<Vec<Option<Answer>>> {
    let dir = cache().join("tmp");
    std::fs::create_dir_all(&dir).map_err(|e| err(&dir, e))?;
    static N: AtomicU32 = AtomicU32::new(0);
    let o = dir.join(format!("{}-{}.o", std::process::id(), N.fetch_add(1, Ordering::Relaxed)));
    let name = o.display().to_string();
    let r = super::run(clang, flags, &["-c", "-O0", "-g0", "-o", &name], src);
    let b = std::fs::read(&o);
    let _ = std::fs::remove_file(&o);
    let (_, e, ok) = r?;
    if !ok {
        return Err(e);
    }
    let b = b.map_err(|e| err(&o, e))?;
    let mut out = vec![None; n];
    let mut at = 0;
    while let Some(i) = b[at..].windows(8).position(|w| w == MARK) {
        let p = at + i + 8;
        at = p;
        let Some(r) = b.get(p..p + 16) else { break };
        let word = |i: usize| u32::from_ne_bytes(r[i..i + 4].try_into().unwrap());
        let (i, kind, v) = (word(0) as usize, word(4), u64::from_ne_bytes(r[8..16].try_into().unwrap()));
        let a = match kind {
            0 => Answer::Number(v.to_string()),
            1 => Answer::Number((v as i64).to_string()),
            2 => Answer::Text(b.get(p + 16..p + 16 + v as usize).unwrap_or(&[]).to_vec()),
            3 => Answer::Text(format!("Int{}", v * 8).into_bytes()),
            4 => Answer::Text(format!("Word{}", v * 8).into_bytes()),
            _ => Answer::Text(if v > 8 { "LDouble" } else if v == 8 { "Double" } else { "Float" }.into()),
        };
        if let Some(o) = out.get_mut(i) {
            *o = Some(a);
        }
    }
    Ok(out)
}

// ----- templates -----

/// Headers in which a function, type or constant may be.
const HEADERS: &[&str] = &[
    "stddef.h", "stdint.h", "stdio.h", "stdlib.h", "string.h", "strings.h", "limits.h", "errno.h", "math.h", "time.h", "signal.h", "fcntl.h", "unistd.h", "dirent.h", "dlfcn.h", "grp.h", "pwd.h",
    "spawn.h", "poll.h", "pthread.h", "sched.h", "semaphore.h", "termios.h", "utime.h", "pty.h", "util.h", "libutil.h", "stropts.h", "netdb.h", "syslog.h", "sys/types.h", "sys/stat.h",
    "sys/time.h", "sys/times.h", "sys/param.h", "sys/resource.h", "sys/wait.h", "sys/mman.h", "sys/file.h", "sys/ioctl.h", "sys/select.h", "sys/socket.h", "sys/uio.h", "sys/un.h",
    "sys/utsname.h", "sys/sysmacros.h", "sys/sendfile.h", "sys/statvfs.h", "sys/eventfd.h", "sys/epoll.h", "sys/inotify.h", "sys/event.h", "sys/xattr.h", "sys/random.h", "sys/syscall.h", "sys/sysctl.h",
    "netinet/in.h", "netinet/tcp.h", "arpa/inet.h", "net/if.h", "langinfo.h", "locale.h", "wchar.h", "wctype.h", "iconv.h", "getopt.h",
];
const SYSTEM: &[&str] = &["_ALL_SOURCE", "_GNU_SOURCE", "_DARWIN_C_SOURCE", "_NETBSD_SOURCE", "_OPENBSD_SOURCE", "_POSIX_PTHREAD_SEMANTICS", "_TANDEM_SOURCE", "__EXTENSIONS__"];

enum Ask {
    Yes(&'static str),
    Line(String),
    Value(String),
    No,
}

/// What a comment of a template asks, such as "Define to 1 if you have the
/// `f' function".
fn ask(name: &str, comment: &str) -> Ask {
    let quoted: Vec<&str> = {
        let mut v = Vec::new();
        let mut s = comment;
        while let Some(i) = s.find(['`', '\'', '<', '\u{2018}']) {
            let from = &s[i..];
            let open = from.chars().next().unwrap();
            let rest = &from[open.len_utf8()..];
            let close: &[char] = if open == '<' { &['>'] } else { &['\'', '\u{2019}'] };
            let Some(j) = rest.find(close) else { break };
            // The one in "don't" does not open anything.
            if i > 0 && open == '\'' && s[..i].ends_with(|c: char| c.is_alphanumeric()) {
                s = rest;
                continue;
            }
            v.push(&rest[..j]);
            s = &rest[j + 1..];
        }
        v
    };
    let ident = |s: &str| !s.is_empty() && s.chars().all(|c| c.is_ascii_alphanumeric() || c == '_');
    let has = |s: &str| comment.contains(s);
    let word = |s: &str| {
        let caps = |w: &&str| w.len() > 2 && w.contains('_') | w.chars().all(|c| c.is_ascii_uppercase()) && w.chars().all(|c| c.is_ascii_uppercase() || c.is_ascii_digit() || c == '_') && !w.starts_with("HAVE_");
        s.split(|c: char| !(c.is_ascii_alphanumeric() || c == '_')).filter(caps).last().map(str::to_string)
    };
    let there = |x: &str| {
        Ask::Line(format!(
            "\n#ifndef {x}\nvoid *shsc_{name}(void) {{ return (void *)(long)({x}); }}\n#endif\n"
        ))
    };
    if SYSTEM.contains(&name) || name == "STDC_HEADERS" || name == "TIME_WITH_SYS_TIME" {
        return Ask::Yes("1");
    }
    match name {
        "HAVE_FORK" | "HAVE_VFORK" | "HAVE_WORKING_FORK" | "HAVE_WORKING_VFORK" => return Ask::Yes("1"),
        // It is asked whether it reports a missing program. Those of Linux and macOS do.
        "USE_POSIX_SPAWN" => return Ask::Yes(""),
        "EXE_EXTENSION" | "PACKAGE_BUGREPORT" | "PACKAGE_URL" => return Ask::Yes("\"\""),
        "HAVE_DEV_PTMX" | "HAVE_DEV_PTC" => return if Path::new(if name.ends_with('X') { "/dev/ptmx" } else { "/dev/ptc" }).exists() { Ask::Yes("1") } else { Ask::No },
        "HAVE_NO_PASSWD_PW_GECOS" | "UNSETENV_RETURNS_VOID" | "USLEEP_RETURNS_VOID" | "HAVE_TZNAME" => return Ask::No,
        "HAVE_TM_ZONE" => return Ask::Line("\nvoid *shsc_tm(struct tm *p) { return &p->tm_zone; }\n".into()),
        _ => {}
    }
    if let Some(x) = name.strip_prefix("CONST_") {
        return Ask::Value(x.into());
    }
    if has("have the declaration of") || name.starts_with("HAVE_DECL_") {
        return match quoted.first() {
            Some(x) if ident(x) => there(x),
            _ => Ask::No,
        };
    }
    if has("header file") {
        return match quoted.first() {
            Some(h) if super::valid_header(h) => Ask::Line(format!("\n#if !__has_include(<{h}>)\n#error \"no\"\n#endif\n")),
            _ => Ask::No,
        };
    }
    if has("is a member of") {
        return match quoted[..] {
            [m, t, ..] if ident(m) => Ask::Line(format!("\nvoid *shsc_{name}({t} *p) {{ return (void *)&p->{m}; }}\n")),
            _ => Ask::No,
        };
    }
    if has("has the type") {
        return quoted.first().map_or(Ask::No, |t| Ask::Line(format!("\nint shsc_{name}(void) {{ return sizeof({t}); }}\n")));
    }
    if has("function") {
        if let Some(f) = quoted.first().filter(|f| ident(f)) {
            // Some are macros with arguments.
            return Ask::Line(format!("\n#ifndef {f}\nvoid *shsc_{name}(void) {{ return (void *)&{f}; }}\n#endif\n"));
        }
    }
    if let Some((t, m)) = comment.split_whitespace().find_map(|w| w.trim_matches(|c: char| !c.is_alphanumeric()).split_once('.')).filter(|(t, m)| ident(t) && ident(m) && *m != "h") {
        return Ask::Line(format!("\nvoid *shsc_{name}(struct {t} *p) {{ return (void *)&p->{m}; }}\n"));
    }
    if let Some(f) = name.strip_prefix("HAVE_").and_then(|n| n.strip_suffix("_FUN")) {
        return Ask::Line(format!("\nvoid *shsc_{name}(void) {{ return (void *)&{}; }}\n", f.to_lowercase()));
    }
    if let Some(t) = name.strip_prefix("HAVE_STRUCT_") {
        return Ask::Line(format!("\nint shsc_{name}(void) {{ return sizeof(struct {}); }}\n", t.to_lowercase()));
    }
    if let Some(l) = name.strip_prefix("HAVE_LIB") {
        let _ = l;
        return Ask::No;
    }
    word(comment).map_or(Ask::No, |x| there(&x))
}

/// The header that `configure` would write from a template.
fn config(template: &str, p: &Parts) -> Res<String> {
    let clang = clang()?;
    let mut flags = p.all_flags()?;
    flags.push("-D_GNU_SOURCE".into());
    let mut lines: Vec<String> = template.lines().map(String::from).collect();
    let mut src: String = HEADERS.iter().map(|h| format!("#if __has_include(<{h}>)\n#include <{h}>\n#endif\n")).collect();
    let mut at = src.lines().count() + 1;
    // The line in the template, its name, and the lines of the question.
    let mut asked: Vec<(usize, String, usize, usize)> = Vec::new();
    let mut values: Vec<(usize, String, String)> = Vec::new();
    let set = |lines: &mut Vec<String>, i: usize, name: &str, to: Option<&str>| {
        let l = &lines[i];
        let start = l.len() - l.trim_start().len();
        lines[i] = match to {
            Some(v) => format!("{}#define {name} {v}", &l[..start]),
            None => format!("/* #undef {name} */"),
        };
    };
    let (mut comment, mut inside) = (String::new(), false);
    for i in 0..lines.len() {
        let l = lines[i].trim().to_string();
        if inside || l.starts_with("/*") {
            if !inside {
                comment.clear();
            }
            comment.push_str(l.trim_start_matches("/*").trim_end_matches("*/"));
            comment.push(' ');
            inside = !l.ends_with("*/");
            continue;
        }
        let Some(name) = l.strip_prefix('#').and_then(|l| l.trim_start().strip_prefix("undef")).map(|n| n.trim().to_string()) else { continue };
        let text = comment.split_whitespace().collect::<Vec<_>>().join(" ");
        match name.as_str() {
            "PACKAGE_NAME" | "PACKAGE_TARNAME" => set(&mut lines, i, &name, Some(&format!("\"{}\"", p.name))),
            "PACKAGE_VERSION" => set(&mut lines, i, &name, Some(&format!("\"{}\"", p.version))),
            "PACKAGE_STRING" => set(&mut lines, i, &name, Some(&format!("\"{} {}\"", p.name, p.version))),
            _ => match ask(&name, &text) {
                Ask::Yes(v) => set(&mut lines, i, &name, Some(v)),
                Ask::No => set(&mut lines, i, &name, None),
                Ask::Value(x) => values.push((i, name, x)),
                Ask::Line(q) => {
                    let n = q.lines().count();
                    src.push_str(&q);
                    asked.push((i, name, at, at + n));
                    at += n;
                }
            },
        }
    }
    let bad = wrong(&clang, &flags, &src)?;
    for (i, name, a, b) in &asked {
        let yes = !bad.iter().any(|l| (a..b).contains(&l));
        let no = if name.starts_with("HAVE_DECL_") { Some("0") } else { None };
        set(&mut lines, *i, name, if yes { Some("1") } else { no });
    }
    if !values.is_empty() {
        let mut src: String = HEAD.to_string() + &HEADERS.iter().map(|h| format!("#if __has_include(<{h}>)\n#include <{h}>\n#endif\n")).collect::<String>();
        for (n, (_, _, x)) in values.iter().enumerate() {
            // Those that are enumerations are no macros, but all that packages ask for are both.
            src.push_str(&format!("#ifdef {x}\nSHSC_NUM({n}, (long long)({x}))\n#endif\n"));
        }
        let a = answers(&clang, &flags, &src, values.len())?;
        for ((i, name, _), a) in values.iter().zip(a) {
            match a {
                Some(Answer::Number(v)) => set(&mut lines, *i, name, Some(&v)),
                _ => set(&mut lines, *i, name, Some("-1")),
            }
        }
    }
    Ok(lines.join("\n") + "\n")
}

// ----- .hsc files -----

#[derive(Debug, PartialEq)]
enum Piece {
    Text(String),
    /// `#key argument`, and its line.
    Special(String, String, usize),
}

/// Splits a file as hsc2hs does: a `#` that stands alone starts something for C.
fn pieces(src: &str) -> Result<Vec<Piece>, (usize, String)> {
    let s = src.as_bytes();
    let (mut out, mut text, mut i, mut line) = (Vec::new(), String::new(), 0, 1);
    let symbol = |c: u8| b"!#$%&*+./<=>?@\\^|-~:".contains(&c);
    let name = |c: u8| c.is_ascii_alphanumeric() || c == b'_';
    let mut from = 0;
    macro_rules! flush {
        ($to:expr) => {
            text.push_str(&src[from..$to]);
        };
    }
    while i < s.len() {
        let c = s[i];
        if c == b'\n' {
            line += 1;
            i += 1;
        } else if name(c) || c >= 128 {
            while i < s.len() && (name(s[i]) || s[i] == b'\'' || s[i] >= 128) {
                i += 1;
            }
        } else if c == b'"' {
            i += 1;
            while i < s.len() && s[i] != b'"' {
                line += (s[i] == b'\n') as usize;
                if s[i] == b'\\' && i + 1 < s.len() {
                    i += 1;
                    line += (s[i] == b'\n') as usize;
                }
                i += 1;
            }
            i += 1;
        } else if c == b'\'' {
            // A character, or a quote of Template Haskell.
            let end = if s.get(i + 1) == Some(&b'\\') { s[i + 2..].iter().position(|c| *c == b'\'').map(|j| i + 2 + j.max(1)) } else { src[i + 1..].chars().next().map(|c| i + 1 + c.len_utf8()) };
            i = match end {
                Some(e) if s.get(e) == Some(&b'\'') && !src[i..e].contains('\n') => e + 1,
                _ => i + 1,
            };
        } else if s[i..].starts_with(b"{-") {
            let mut deep = 0;
            loop {
                if s[i..].starts_with(b"{-") {
                    deep += 1;
                    i += 2;
                } else if s[i..].starts_with(b"-}") {
                    deep -= 1;
                    i += 2;
                    if deep == 0 {
                        break;
                    }
                } else if i < s.len() {
                    line += (s[i] == b'\n') as usize;
                    i += 1;
                } else {
                    break;
                }
            }
        } else if symbol(c) {
            let a = i;
            while i < s.len() && symbol(s[i]) && !s[i..].starts_with(b"{-") {
                i += 1;
            }
            let w = &src[a..i];
            if w.len() > 1 && w.bytes().all(|c| c == b'-') {
                while i < s.len() && s[i] != b'\n' {
                    i += 1;
                }
            } else if w == "##" {
                flush!(a);
                text.push('#');
                from = i;
            } else if w == "#" {
                flush!(a);
                while i < s.len() && (s[i] == b' ' || s[i] == b'\t') {
                    i += 1;
                }
                let brace = s.get(i) == Some(&b'{');
                if brace {
                    i += 1;
                    while i < s.len() && s[i].is_ascii_whitespace() {
                        line += (s[i] == b'\n') as usize;
                        i += 1;
                    }
                }
                let k = i;
                while i < s.len() && name(s[i]) {
                    i += 1;
                }
                let key = &src[k..i];
                if key.is_empty() {
                    if !brace && matches!(s.get(i), Some(b'\n') | Some(b'!') | None) {
                        // `#!` and an empty directive.
                        from = a;
                        continue;
                    }
                    return Err((line, "a `#' that is not followed by a name; write `##' for the symbol".into()));
                }
                let at = line;
                let (b, e) = argument(s, i, brace, &mut line).ok_or((at, format!("the argument of #{key} does not end")))?;
                let arg = src[i..b].trim().replace("\\\n", " ").replace('\n', " ");
                i = e;
                from = e;
                out.push(Piece::Text(std::mem::take(&mut text)));
                out.push(Piece::Special(key.into(), arg, at));
            }
        } else {
            i += 1;
        }
    }
    let end = s.len();
    flush!(end);
    out.push(Piece::Text(text));
    Ok(out)
}

/// Where the C text from `i` ends, and where Haskell goes on: at the end of the
/// line or at a bracket that it did not open.
fn argument(s: &[u8], mut i: usize, brace: bool, line: &mut usize) -> Option<(usize, usize)> {
    let mut open = 0;
    loop {
        match *s.get(i).unwrap_or(&0) {
            0 => return (!brace && open == 0).then_some((i, i)),
            b'\n' if !brace && open == 0 => return Some((i, i)),
            b'\n' => *line += 1,
            b'\\' if s.get(i + 1) == Some(&b'\n') => {
                *line += 1;
                i += 1;
            }
            b'(' | b'[' | b'{' => open += 1,
            b'}' if brace && open == 0 => return Some((i, i + 1)),
            b')' | b']' | b'}' if open == 0 => return (!brace).then_some((i, i)),
            b')' | b']' | b'}' => open -= 1,
            b'/' if s.get(i + 1) == Some(&b'*') => {
                i += 2;
                while i < s.len() && !s[i..].starts_with(b"*/") {
                    *line += (s[i] == b'\n') as usize;
                    i += 1;
                }
                i += 1;
            }
            b'/' if s.get(i + 1) == Some(&b'/') => {
                while i < s.len() && s[i] != b'\n' {
                    i += 1;
                }
                continue;
            }
            q @ (b'"' | b'\'') => {
                let start = i;
                i += 1;
                while i < s.len() && s[i] != q {
                    if s[i] == b'\n' {
                        // An apostrophe in a comment or in Haskell.
                        i = start;
                        break;
                    }
                    i += if s[i] == b'\\' { 2 } else { 1 };
                }
            }
            _ => {}
        }
        i += 1;
    }
}

/// Splits at commas outside of brackets.
fn split(s: &str) -> Vec<&str> {
    let (mut out, mut open, mut from, mut quote) = (Vec::new(), 0, 0, None);
    for (i, c) in s.char_indices() {
        match (quote, c) {
            (Some(q), c) if c == q => quote = None,
            (Some(_), _) => {}
            (_, '"' | '\'') => quote = Some(c),
            (_, '(' | '[' | '{') => open += 1,
            (_, ')' | ']' | '}') => open -= 1,
            (_, ',') if open == 0 => {
                out.push(s[from..i].trim());
                from = i + 1;
            }
            _ => {}
        }
    }
    out.push(s[from..].trim());
    out
}

/// `CONST_NAME` as Haskell has it: `constName`.
fn haskell_name(c: &str) -> String {
    let (mut o, mut up) = (String::new(), false);
    for (i, ch) in c.trim_start_matches('_').chars().enumerate() {
        match ch {
            '_' => up = true,
            c if up && i > 0 => {
                o.push(c.to_ascii_uppercase());
                up = false;
            }
            c => o.push(c.to_ascii_lowercase()),
        }
    }
    o
}

/// What becomes of the parts in the end.
enum Out {
    Text(String),
    /// Text before and after an answer.
    Around(&'static str, &'static str),
    /// The string itself, or as Haskell writes it.
    Raw,
    Shown,
}

fn hsc(clang: &Path, flags: &[String], file: &Path, src: &str) -> Res<String> {
    let at = |l: usize, e: String| format!("{}:{l}:1: error: {e}", file.display());
    let ps = pieces(src).map_err(|(l, e)| at(l, e))?;
    let name = file.display().to_string().replace(['\\', '"'], "");
    let mut top = String::from("#include <stddef.h>\n#include <HsFFI.h>\n");
    // Formats that `#let` brings.
    let mut lets: Vec<(String, String)> = Vec::new();
    for p in &ps {
        let Piece::Special(k, a, l) = p else { continue };
        match k.as_str() {
            "include" | "define" | "undef" | "if" | "ifdef" | "ifndef" | "elif" | "else" | "endif" | "error" | "warning" => {
                top.push_str(&format!("#line {l} \"{name}\"\n#{k} {a}\n"));
            }
            // clang has the alignment of all types; old files bring it themselves.
            "let" if a.starts_with("alignment") => {}
            "let" => {
                let (head, body) = a.split_once('=').ok_or_else(|| at(*l, "#let needs a `='".into()))?;
                let (n, params) = head.trim().split_once(char::is_whitespace).unwrap_or((head.trim(), ""));
                let body = split(body);
                let format = body[0].trim_matches('"').to_string();
                for (i, e) in body[1..].iter().enumerate() {
                    top.push_str(&format!("#define shsc_let_{n}_{i}({}) {e}\n", params.trim()));
                }
                lets.push((n.into(), format));
            }
            "def" => return Err(at(*l, "#def is not supported; put the function into a C file".into())),
            _ => {}
        }
    }
    let (mut body, mut out) = (String::new(), Vec::new());
    for p in &ps {
        let (k, a, l) = match p {
            Piece::Text(t) => {
                if !t.is_empty() {
                    body.push_str(&format!("SHSC_HERE({})\n", out.len()));
                    out.push(Out::Text(t.clone()));
                }
                continue;
            }
            Piece::Special(k, a, l) => (k.as_str(), a.as_str(), *l),
        };
        body.push_str(&format!("#line {l} \"{name}\"\n"));
        let mut num = |out: &mut Vec<Out>, e: &str, before, after| {
            body.push_str(&format!("SHSC_NUM({}, ({e}))\n", out.len()));
            out.push(Out::Around(before, after));
        };
        let field = || a.split_once(',').map(|(t, f)| format!("offsetof({}, {})", t.trim(), f.trim())).ok_or_else(|| at(l, format!("#{k} needs a type and a field")));
        match k {
            "if" | "ifdef" | "ifndef" | "elif" | "else" | "endif" | "error" => body.push_str(&format!("#{k} {a}\n")),
            "include" | "define" | "undef" | "let" | "warning" | "line" => {}
            _ if lets.iter().any(|x| x.0 == k) => {
                let mut f = lets.iter().rfind(|x| x.0 == k).unwrap().1.as_str();
                let mut i = 0;
                while let Some(j) = f.find('%') {
                    let kind = f[j + 1..].find(|c: char| c.is_ascii_alphabetic() && !"lhzjt".contains(c) || c == '%').map(|n| n + j + 1).ok_or_else(|| at(l, format!("cannot understand the format of #{k}")))?;
                    body.push_str(&format!("SHSC_HERE({})\n", out.len()));
                    out.push(Out::Text(f[..j].replace("\\n", "\n")));
                    let e = format!("shsc_let_{k}_{i}({a})");
                    match f.as_bytes()[kind] {
                        b'%' => out.push(Out::Text("%".into())),
                        b's' => {
                            body.push_str(&format!("SHSC_STR({}, {e})\n", out.len()));
                            out.push(Out::Raw);
                        }
                        b'd' | b'u' | b'i' => {
                            body.push_str(&format!("SHSC_NUM({}, ({e}))\n", out.len()));
                            out.push(Out::Around("", ""));
                        }
                        _ => return Err(at(l, format!("cannot understand the format of #{k}"))),
                    }
                    i += 1;
                    f = &f[kind + 1..];
                }
                body.push_str(&format!("SHSC_HERE({})\n", out.len()));
                out.push(Out::Text(f.replace("\\n", "\n")));
            }
            "const" => num(&mut out, a, "", ""),
            "const_str" => {
                body.push_str(&format!("SHSC_STR({}, {a})\n", out.len()));
                out.push(Out::Shown);
            }
            "type" => {
                body.push_str(&format!("SHSC_TYPE({}, {a})\n", out.len()));
                out.push(Out::Raw);
            }
            "size" => num(&mut out, &format!("sizeof({a})"), "(", ")"),
            "alignment" => num(&mut out, &format!("_Alignof({a})"), "(", ")"),
            "offset" => num(&mut out, &field()?, "(", ")"),
            "peek" => num(&mut out, &field()?, "(\\hsc_ptr -> peekByteOff hsc_ptr ", ")"),
            "poke" => num(&mut out, &field()?, "(\\hsc_ptr -> pokeByteOff hsc_ptr ", ")"),
            "ptr" => num(&mut out, &field()?, "(\\hsc_ptr -> hsc_ptr `plusPtr` ", ")"),
            "enum" => {
                let l = split(a);
                let [t, con, names @ ..] = &l[..] else { return Err(at(p_line(p), "#enum needs a type and a constructor".into())) };
                for n in names.iter().filter(|n| !n.is_empty()) {
                    let (h, c) = n.split_once('=').map_or((haskell_name(n), *n), |(h, c)| (h.trim().to_string(), c.trim()));
                    body.push_str(&format!("SHSC_HERE({})\n", out.len()));
                    out.push(Out::Text(format!("{h} :: {t}\n{h} = {con} ")));
                    body.push_str(&format!("SHSC_NUM({}, ({c}))\n", out.len()));
                    out.push(Out::Around("(", ")\n"));
                }
            }
            _ => return Err(at(l, format!("`#{k}' means nothing to hsc2hs"))),
        }
    }
    let got = answers(clang, flags, &format!("{HEAD}{top}\n{body}"), out.len()).map_err(|e| {
        let e: Vec<&str> = e.lines().take(8).collect();
        format!("{}: error: C in this file does not compile:\n{}", file.display(), e.join("\n"))
    })?;
    let mut r = String::with_capacity(src.len());
    for (o, a) in out.iter().zip(got) {
        match (o, a) {
            (_, None) => {}
            (Out::Text(t), _) => r.push_str(t),
            (Out::Around(a, b), Some(Answer::Number(n))) => {
                // `f x (-1)` would be a subtraction without them.
                let n = if n.starts_with('-') && a.is_empty() { format!("({n})") } else { n };
                r.push_str(&format!("{a}{n}{b}"));
            }
            (Out::Shown, Some(Answer::Text(t))) => {
                r.push('"');
                for b in t {
                    match b {
                        b'"' | b'\\' => r.extend(['\\', b as char]),
                        32..=126 => r.push(b as char),
                        _ => r.push_str(&format!("\\{b}\\&")),
                    }
                }
                r.push('"');
            }
            (_, Some(Answer::Text(t))) => r.push_str(&String::from_utf8_lossy(&t)),
            (Out::Raw | Out::Shown, Some(Answer::Number(n))) => r.push_str(&n),
        }
    }
    Ok(r)
}
fn p_line(p: &Piece) -> usize {
    match p {
        Piece::Special(_, _, l) => *l,
        _ => 0,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn splits() {
        let p = |s: &str| pieces(s).unwrap();
        let t = |s: &str| Piece::Text(s.into());
        let c = |k: &str, a: &str, l| Piece::Special(k.into(), a.into(), l);
        assert_eq!(p("x = (#const A) + 1\ny"), [t("x = ("), c("const", "A", 1), t(") + 1\ny")]);
        assert_eq!(p("-- #a\nf## '#' \"#\" {- #b -} (## x ##)"), [t("-- #a\nf# '#' \"#\" {- #b -} (# x #)")]);
        assert_eq!(p("a #{peek struct s, f[0]} p"), [t("a "), c("peek", "struct s, f[0]", 1), t(" p")]);
        assert_eq!(p("\n#define F(x) \\\n x\nz"), [t("\n"), c("define", "F(x)   x", 2), t("\nz")]);
    }

    #[test]
    fn names() {
        assert_eq!(haskell_name("AF_INET"), "afInet");
        assert_eq!(split("a, f(b, c), \"x,\""), ["a", "f(b, c)", "\"x,\""]);
    }
}

#!/usr/bin/env python3
"""Writes lib/GHC/Prim.hs: GHC's primitive operations, made from ours."""
import os, re

out = []
names = []
pats = []


def item(name, ty, *defs):
    """A function with its type and equations; `@` stands for its name."""
    n = name if re.match(r"[A-Za-z]", name) else f"({name})"
    names.append(n)
    out.append(f"{n} :: {ty}\n" + "\n".join(d.replace("@", name) for d in defs))


def prim(name, op, ty, export=True):
    if export:
        names.append(name)
    out.append(f'foreign import prim "{op}" {name} :: {ty}')


# ----- numbers -----

I, W = "Int#", "Word#"
for n, f in [("and", "andI"), ("or", "orI"), ("xor", "xorI")]:
    item(f"{n}#", f"{W} -> {W} -> {W}", f"@ a b = int2Word# ({f}# (word2Int# a) (word2Int# b))")
item("not#", f"{W} -> {W}", "@ a = int2Word# (notI# (word2Int# a))")
for n, f in [("uncheckedShiftL#", "shlI#"), ("uncheckedShiftRL#", "srlI#")]:
    item(n, f"{W} -> {I} -> {W}", f"@ a n = int2Word# ({f} (word2Int# a) n)")
for n, f, z in [("shiftL#", "uncheckedShiftL#", "0##"), ("shiftRL#", "uncheckedShiftRL#", "0##")]:
    item(n, f"{W} -> {I} -> {W}", f"@ a n = case n >=# 64# of 0# -> {f} a n; _ -> {z}")
for n, f in [("iShiftL#", "shlI#"), ("iShiftRL#", "srlI#")]:
    item(n, f"{I} -> {I} -> {I}", f"@ a n = case n >=# 64# of 0# -> {f} a n; _ -> 0#")
item("iShiftRA#", f"{I} -> {I} -> {I}", "@ a n = case n >=# 64# of 0# -> sraI# a n; _ -> sraI# a 63#")
for n, f in [("uncheckedIShiftL#", "shlI#"), ("uncheckedIShiftRA#", "sraI#"), ("uncheckedIShiftRL#", "srlI#")]:
    item(n, f"{I} -> {I} -> {I}", f"@ a n = {f} a n")
item("gtWord#", f"{W} -> {W} -> {I}", "@ a b = ltWord# b a")
item("geWord#", f"{W} -> {W} -> {I}", "@ a b = leWord# b a")
item("neWord#", f"{W} -> {W} -> {I}", "@ a b = word2Int# a /=# word2Int# b")
item("addIntC#", f"{I} -> {I} -> (# {I}, {I} #)", "@ a b = (# a +# b, addOv# a b #)")
item("subIntC#", f"{I} -> {I} -> (# {I}, {I} #)", "@ a b = (# a -# b, subOv# a b #)")
item("mulIntMayOflo#", f"{I} -> {I} -> {I}", "@ a b = mulOv# a b")
item("addWordC#", f"{W} -> {W} -> (# {W}, {I} #)", "@ a b = let r = plusWord# a b in (# r, ltWord# r a #)")
item("subWordC#", f"{W} -> {W} -> (# {W}, {I} #)", "@ a b = (# minusWord# a b, ltWord# a b #)")
item("plusWord2#", f"{W} -> {W} -> (# {W}, {W} #)", "@ a b = let r = plusWord# a b in (# int2Word# (ltWord# r a), r #)")
prim("mulHiW#", "word_mulhi", f"{W} -> {W} -> {W}", False)
prim("mulHiI#", "int_mulhi", f"{I} -> {I} -> {I}", False)
item("timesWord2#", f"{W} -> {W} -> (# {W}, {W} #)", "@ a b = (# mulHiW# a b, timesWord# a b #)")
item("timesInt2#", f"{I} -> {I} -> (# {I}, {I}, {I} #)", "@ a b = (# mulOv# a b, mulHiI# a b, a *# b #)")
item("quotRemInt#", f"{I} -> {I} -> (# {I}, {I} #)", "@ a b = (# quotInt# a b, remInt# a b #)")
item("quotRemWord#", f"{W} -> {W} -> (# {W}, {W} #)", "@ a b = (# quotWord# a b, remWord# a b #)")
prim("wideQuot#", "c:hs_wide_quot", f"{W} -> {W} -> {W} -> {W}", False)
prim("wideRem#", "c:hs_wide_rem", f"{W} -> {W} -> {W} -> {W}", False)
item("quotRemWord2#", f"{W} -> {W} -> {W} -> (# {W}, {W} #)", "@ a b c = (# wideQuot# a b c, wideRem# a b c #)")
prim("bswap#", "int_bswap", f"{W} -> {W}", False)
prim("bitrev#", "int_bitrev", f"{W} -> {W}", False)
for n, f in [("popCnt", "popCnt"), ("clz", "clz"), ("ctz", "ctz")]:
    item(f"{n}#", f"{W} -> {W}", f"@ a = int2Word# (B.{f}# (word2Int# a))")
    item(f"{n}64#", f"Word64# -> {W}", f"@ a = int2Word# (B.{f}# (word2Int# a))")
    for b in (8, 16, 32):
        x = f"narrowU{b}# a"
        if n == "clz":
            d = f"minusWord# (clz# ({x})) {64 - b}##"
        elif n == "ctz":
            d = f"ctz# (or# a {1 << b}##)"
        else:
            d = f"{n}# ({x})"
        item(f"{n}{b}#", f"{W} -> {W}", f"@ a = {d}")
for n, f in [("byteSwap", "bswap#"), ("bitReverse", "bitrev#")]:
    item(f"{n}#", f"{W} -> {W}", f"@ a = {f} a")
    item(f"{n}64#", "Word64# -> Word64#", f"@ a = {f} a")
    for b in (8, 16, 32):
        if n == "byteSwap" and b == 8:
            continue
        item(f"{n}{b}#", f"{W} -> {W}", f"@ a = uncheckedShiftRL# ({f} a) {64 - b}#")
for n in ("pdep", "pext"):
    prim(f"{n}#", f"c:hs_{n}", f"{W} -> {W} -> {W}")
    item(f"{n}64#", "Word64# -> Word64# -> Word64#", f"@ a b = {n}# a b")
    for b in (8, 16, 32):
        item(f"{n}{b}#", f"{W} -> {W} -> {W}", f"@ a b = narrowU{b}# ({n}# a (narrowU{b}# b))")
for b in (8, 16, 32):
    item(f"narrow{b}Int#", f"{I} -> {I}", f"@ a = narrowS{b}# a")
    item(f"narrow{b}Word#", f"{W} -> {W}", f"@ a = narrowU{b}# a")

# Numbers of a fixed width are kept as wide ones, always in range.
for b in (8, 16, 32, 64):
    T, U = f"Int{b}#", f"Word{b}#"
    ns = (lambda x: f"narrowS{b}# ({x})") if b < 64 else (lambda x: x)
    nu = (lambda x: f"narrowU{b}# ({x})") if b < 64 else (lambda x: x)
    item(f"intToInt{b}#", f"{I} -> {T}", f"@ a = {ns('a')}")
    item(f"int{b}ToInt#", f"{T} -> {I}", "@ a = a")
    item(f"wordToWord{b}#", f"{W} -> {U}", f"@ a = {nu('a')}")
    item(f"word{b}ToWord#", f"{U} -> {W}", "@ a = a")
    item(f"int{b}ToWord{b}#", f"{T} -> {U}", f"@ a = {nu('int2Word# a')}")
    item(f"word{b}ToInt{b}#", f"{U} -> {T}", f"@ a = {ns('word2Int# a')}")
    item(f"negateInt{b}#", f"{T} -> {T}", f"@ a = {ns('negateInt# a')}")
    for n, f in [("plus", "+#"), ("sub", "-#"), ("times", "*#")]:
        item(f"{n}Int{b}#", f"{T} -> {T} -> {T}", f"@ a b = {ns(f'a {f} b')}")
    for n, f in [("plus", "plus"), ("sub", "minus"), ("times", "times")]:
        item(f"{n}Word{b}#", f"{U} -> {U} -> {U}", f"@ a b = {nu(f'{f}Word# a b')}")
    item(f"quotInt{b}#", f"{T} -> {T} -> {T}", f"@ a b = {ns('quotInt# a b')}")
    item(f"remInt{b}#", f"{T} -> {T} -> {T}", "@ a b = remInt# a b")
    item(f"quotWord{b}#", f"{U} -> {U} -> {U}", "@ a b = quotWord# a b")
    item(f"remWord{b}#", f"{U} -> {U} -> {U}", "@ a b = remWord# a b")
    if b < 64:
        item(f"quotRemInt{b}#", f"{T} -> {T} -> (# {T}, {T} #)", f"@ a b = (# quotInt{b}# a b, remInt# a b #)")
        item(f"quotRemWord{b}#", f"{U} -> {U} -> (# {U}, {U} #)", "@ a b = (# quotWord# a b, remWord# a b #)")
    for n, f in [("eq", "==#"), ("ne", "/=#"), ("lt", "<#"), ("le", "<=#"), ("gt", ">#"), ("ge", ">=#")]:
        item(f"{n}Int{b}#", f"{T} -> {T} -> {I}", f"@ a b = a {f} b")
        item(f"{n}Word{b}#", f"{U} -> {U} -> {I}", f"@ a b = {n}Word# a b")
    s = "64" if b == 64 else f"Word{b}"
    for n in ("and", "or", "xor"):
        item(f"{n}{s}#", f"{U} -> {U} -> {U}", f"@ a b = {n}# a b")
    item(f"not{s}#", f"{U} -> {U}", f"@ a = {nu('not# a')}")
    if b == 64:
        item("uncheckedIShiftL64#", f"{T} -> {I} -> {T}", "@ a n = shlI# a n")
        item("uncheckedIShiftRA64#", f"{T} -> {I} -> {T}", "@ a n = sraI# a n")
        item("uncheckedIShiftRL64#", f"{T} -> {I} -> {T}", "@ a n = srlI# a n")
        item("uncheckedShiftL64#", f"{U} -> {I} -> {U}", "@ a n = uncheckedShiftL# a n")
        item("uncheckedShiftRL64#", f"{U} -> {I} -> {U}", "@ a n = uncheckedShiftRL# a n")
    else:
        item(f"uncheckedShiftLInt{b}#", f"{T} -> {I} -> {T}", f"@ a n = {ns('shlI# a n')}")
        item(f"uncheckedShiftRAInt{b}#", f"{T} -> {I} -> {T}", "@ a n = sraI# a n")
        item(f"uncheckedShiftRLInt{b}#", f"{T} -> {I} -> {T}", f"@ a n = narrowS{b}# (word2Int# (uncheckedShiftRL# (narrowU{b}# (int2Word# a)) n))")
        item(f"uncheckedShiftLWord{b}#", f"{U} -> {I} -> {U}", f"@ a n = {nu('uncheckedShiftL# a n')}")
        item(f"uncheckedShiftRLWord{b}#", f"{U} -> {I} -> {U}", "@ a n = uncheckedShiftRL# a n")

F, D = "Float#", "Double#"
for n, f in [("plus", "+##"), ("minus", "-##"), ("times", "*##"), ("divide", "/##")]:
    item(f"{n}Float#", f"{F} -> {F} -> {F}", f"@ a b = double2Float# (float2Double# a {f} float2Double# b)")
for n, f in [("eq", "==##"), ("ne", "/=##"), ("lt", "<##"), ("le", "<=##"), ("gt", ">##"), ("ge", ">=##")]:
    item(f"{n}Float#", f"{F} -> {F} -> {I}", f"@ a b = float2Double# a {f} float2Double# b")
item("powerFloat#", f"{F} -> {F} -> {F}", "@ a b = double2Float# (powDouble# (float2Double# a) (float2Double# b))")
for n in "exp expm1 log log1p sin cos tan asin acos atan sinh cosh tanh asinh acosh atanh sqrt negate fabs".split():
    item(f"{n}Float#", f"{F} -> {F}", f"@ a = double2Float# ({n}Double# (float2Double# a))")
item("int2Float#", f"{I} -> {F}", "@ a = double2Float# (int2Double# a)")
item("float2Int#", f"{F} -> {I}", "@ a = double2Int# (float2Double# a)")
prim("word2Double#", "word_to_double", f"{W} -> {D}")
item("word2Float#", f"{W} -> {F}", "@ a = double2Float# (word2Double# a)")
item("**##", f"{D} -> {D} -> {D}", "a **## b = powDouble# a b")
prim("fma#", "c:fma", f"{D} -> {D} -> {D} -> {D}", False)
for n, x, z in [("fmadd", "a", "c"), ("fmsub", "a", "(negateDouble# c)"), ("fnmadd", "(negateDouble# a)", "c"), ("fnmsub", "(negateDouble# a)", "(negateDouble# c)")]:
    item(f"{n}Double#", f"{D} -> {D} -> {D} -> {D}", f"@ a b c = fma# {x} b {z}")
    item(f"{n}Float#", f"{F} -> {F} -> {F} -> {F}", f"@ x y z = double2Float# ({n}Double# (float2Double# x) (float2Double# y) (float2Double# z))")
item("castDoubleToWord64#", f"{D} -> Word64#", "@ a = int2Word# (doubleBits# a)")
item("castWord64ToDouble#", f"Word64# -> {D}", "@ a = doubleFromBits# (word2Int# a)")
prim("castFloatToWord32#", "c:hs_float_bits", f"{F} -> Word32#")
prim("castWord32ToFloat#", "c:hs_float_from_bits", f"Word32# -> {F}")
item("decodeDouble_Int64#", f"{D} -> (# Int64#, {I} #)", "@ a = case decodeFloat (D# a) of (m, I# e) -> case integerToInt m of I# i -> (# i, e #)")
item("decodeFloat_Int#", f"{F} -> (# {I}, {I} #)", "@ a = case decodeFloat (F# a) of (m, I# e) -> case integerToInt m of I# i -> (# i, e #)")
item("decodeDouble_2Int#", f"{D} -> (# {I}, {W}, {W}, {I} #)",
     "@ a = case decodeDouble_Int64# a of",
     "  (# m, e #) -> case m <# 0# of",
     "    0# -> (# 1#, uncheckedShiftRL# (int2Word# m) 32#, narrowU32# (int2Word# m), e #)",
     "    _ -> let n = int2Word# (negateInt# m) in (# -1#, uncheckedShiftRL# n 32#, narrowU32# n, e #)")

# ----- addresses -----

A, S = "Addr#", "State# s"
item("nullAddr#", A, "@ = int2Addr# 0#")
item("neAddr#", f"{A} -> {A} -> {I}", "@ a b = addr2Int# a /=# addr2Int# b")
item("gtAddr#", f"{A} -> {A} -> {I}", "@ a b = ltAddr# b a")
item("geAddr#", f"{A} -> {A} -> {I}", "@ a b = leAddr# b a")
item("remAddr#", f"{A} -> {I} -> {I}", "@ a n = remInt# (addr2Int# a) n")
prim("cstringLength#", "c:hs_c_length", f"{A} -> {I}")

# ----- memory -----

B, M = "ByteArray#", "MutableByteArray# s"
prim("data#", "unsafe_coerce", f"{B} -> {A}", False)
item("byteArrayContents#", f"{B} -> {A}", "@ b = plusAddr# (data# b) 16#")
item("mutableByteArrayContents#", f"{M} -> {A}", "@ b = plusAddr# (bytesAddr# b) 16#")
SP = "StablePtr# a"
kinds = [
    ("Char", 1, "Char#", "u8", "8"), ("WideChar", 4, "Char#", "u32", "32"), ("Int", 8, I, "64", "64"), ("Word", 8, W, "64", "64"),
    ("Addr", 8, A, "64", "64"), ("Double", 8, D, "64", "64"), ("Float", 4, F, "f32", "f32"), ("StablePtr", 8, SP, "64", "64"),
    ("Int8", 1, "Int8#", "i8", "8"), ("Int16", 2, "Int16#", "i16", "16"), ("Int32", 4, "Int32#", "i32", "32"), ("Int64", 8, "Int64#", "64", "64"),
    ("Word8", 1, "Word8#", "u8", "8"), ("Word16", 2, "Word16#", "u16", "16"), ("Word32", 4, "Word32#", "u32", "32"), ("Word64", 8, "Word64#", "64", "64"),
]
for k, size, t, r, w in kinds:
    prim(f"get{k}#", f"addr_read_{r}", f"{A} -> {I} -> {S} -> (# {S}, {t} #)", False)
    prim(f"put{k}#", f"addr_write_{w}", f"{A} -> {I} -> {t} -> {S} -> (# {S}, () #)", False)
    at = {1: "i", 2: "(shlI# i 1#)", 4: "(shlI# i 2#)", 8: "(shlI# i 3#)"}[size]
    forms = [("OffAddr", A, "p", at)]
    if k != "Word8":
        forms.append(("Word8OffAddrAs", A, "p", "i"))
    forms.append(("Array", None, None, at))
    if k != "Word8":
        forms.append(("Word8ArrayAs", None, None, "i"))
    for form, ptr, p, ix in forms:
        n = f"{k}{form}#" if form in ("OffAddr", "Array") else f"{form}{k}#"
        if n != "CharOffAddr#":  # ours is a primitive of its own
            item(f"index{n}", f"{ptr or B} -> {I} -> {t}", f"@ p i = case get{k}# {p or '(byteArrayContents# p)'} {ix} world# of (# _, x #) -> x")
        item(f"read{n}", f"{ptr or M} -> {I} -> {S} -> (# {S}, {t} #)", f"@ p i s = get{k}# {p or '(mutableByteArrayContents# p)'} {ix} s")
        item(f"write{n}", f"{ptr or M} -> {I} -> {t} -> {S} -> {S}", f"@ p i x s = case put{k}# {p or '(mutableByteArrayContents# p)'} {ix} x s of (# t, _ #) -> t")

prim("move#", "c:hs_move", f"{A} -> {A} -> {I} -> {S} -> (# {S}, {I} #)", False)
prim("fill#", "c:hs_set_bytes", f"{A} -> {I} -> {I} -> {S} -> (# {S}, {I} #)", False)
prim("compare#", "c:hs_compare", f"{A} -> {A} -> {I} -> {S} -> (# {S}, {I} #)", False)
prim("shrink#", "c:hs_shrink", f"{M} -> {I} -> {S} -> (# {S}, {I} #)", False)
prim("shrinkA#", "c:hs_shrink", f"MutableArray# s a -> {I} -> {S} -> (# {S}, {I} #)", False)
prim("newByteArray#", "c:hs_new_raw", f"{I} -> {S} -> (# {S}, {M} #)")
prim("newAlignedPinnedByteArray#", "c:hs_new_pinned", f"{I} -> {I} -> {S} -> (# {S}, {M} #)")
item("newPinnedByteArray#", f"{I} -> {S} -> (# {S}, {M} #)", "@ n s = newAlignedPinnedByteArray# n 16# s")
prim("isByteArrayPinned#", "c:hs_is_pinned", f"{B} -> {I}")
prim("isMutableByteArrayPinned#", "c:hs_is_pinned", f"{M} -> {I}")
prim("sizeofByteArray#", "size_bytes", f"{B} -> {I}")
prim("sizeofMutableByteArray#", "size_bytes", f"{M} -> {I}")
item("getSizeofMutableByteArray#", f"{M} -> {S} -> (# {S}, {I} #)", "@ b s = case sizeofMutableByteArray# b of n -> (# s, n #)")
item("shrinkMutableByteArray#", f"{M} -> {I} -> {S} -> {S}", "@ b n s = case shrink# b n s of (# t, _ #) -> t")
item("resizeMutableByteArray#", f"{M} -> {I} -> {S} -> (# {S}, {M} #)",
     "@ b n s = case sizeofMutableByteArray# b of",
     "  m -> case n <=# m of",
     "    0# -> case newByteArray# n s of (# t, c #) -> case copyMutableByteArray# b 0# c 0# m t of u -> (# u, c #)",
     "    _ -> case shrink# b n s of (# t, _ #) -> (# t, b #)")
prim("frozen#", "unsafe_coerce", f"{M} -> {B}", False)
prim("thawed#", "unsafe_coerce", f"{B} -> {M}", False)
item("unsafeFreezeByteArray#", f"{M} -> {S} -> (# {S}, {B} #)", "@ b s = (# s, frozen# b #)")
item("unsafeThawByteArray#", f"{B} -> {S} -> (# {S}, {M} #)", "@ b s = (# s, thawed# b #)")


def mover(name, ty, src, dst, n="n", params=""):
    item(name, ty, f"@ {params} s = case move# {dst} {src} {n} s of (# t, _ #) -> t")


b, m = "(plusAddr# (byteArrayContents# a) i)", "(plusAddr# (mutableByteArrayContents# a) i)"
to = "(plusAddr# (mutableByteArrayContents# b) j)"
mover("copyByteArray#", f"{B} -> {I} -> {M} -> {I} -> {I} -> {S} -> {S}", b, to, params="a i b j n")
mover("copyMutableByteArray#", f"{M} -> {I} -> {M} -> {I} -> {I} -> {S} -> {S}", m, to, params="a i b j n")
mover("copyMutableByteArrayNonOverlapping#", f"{M} -> {I} -> {M} -> {I} -> {I} -> {S} -> {S}", m, to, params="a i b j n")
mover("copyByteArrayToAddr#", f"{B} -> {I} -> {A} -> {I} -> {S} -> {S}", b, "p", params="a i p n")
mover("copyMutableByteArrayToAddr#", f"{M} -> {I} -> {A} -> {I} -> {S} -> {S}", m, "p", params="a i p n")
mover("copyAddrToByteArray#", f"{A} -> {M} -> {I} -> {I} -> {S} -> {S}", "p", to, params="p b j n")
mover("copyAddrToAddr#", f"{A} -> {A} -> {I} -> {S} -> {S}", "p", "q", params="p q n")
mover("copyAddrToAddrNonOverlapping#", f"{A} -> {A} -> {I} -> {S} -> {S}", "p", "q", params="p q n")
item("setByteArray#", f"{M} -> {I} -> {I} -> {I} -> {S} -> {S}", "@ a i n x s = case fill# (plusAddr# (mutableByteArrayContents# a) i) x n s of (# t, _ #) -> t")
item("setAddrRange#", f"{A} -> {I} -> {I} -> {S} -> {S}", "@ a n x s = case fill# a x n s of (# t, _ #) -> t")
item("compareByteArrays#", f"{B} -> {I} -> {B} -> {I} -> {I} -> {I}",
     "@ a i b j n = case compare# (plusAddr# (byteArrayContents# a) i) (plusAddr# (byteArrayContents# b) j) n world# of (# _, r #) -> r")

# Threads switch only where something is allocated, so not in between here.
ops = [("Add", "x +# y", "plusWord# x y"), ("Sub", "x -# y", "minusWord# x y"), ("And", "andI# x y", "and# x y"), ("Nand", "notI# (andI# x y)", "not# (and# x y)"),
       ("Or", "orI# x y", "or# x y"), ("Xor", "xorI# x y", "xor# x y")]
for n, i, w in ops:
    item(f"fetch{n}IntArray#", f"{M} -> {I} -> {I} -> {S} -> (# {S}, {I} #)", f"@ a i y s = case readIntArray# a i s of (# t, x #) -> case writeIntArray# a i ({i}) t of u -> (# u, x #)")
    item(f"fetch{n}WordAddr#", f"{A} -> {W} -> {S} -> (# {S}, {W} #)", f"@ p y s = case readWordOffAddr# p 0# s of (# t, x #) -> case writeWordOffAddr# p 0# ({w}) t of u -> (# u, x #)")
item("atomicReadIntArray#", f"{M} -> {I} -> {S} -> (# {S}, {I} #)", "@ a i s = readIntArray# a i s")
item("atomicWriteIntArray#", f"{M} -> {I} -> {I} -> {S} -> {S}", "@ a i x s = writeIntArray# a i x s")
item("atomicReadWordAddr#", f"{A} -> {S} -> (# {S}, {W} #)", "@ p s = readWordOffAddr# p 0# s")
item("atomicWriteWordAddr#", f"{A} -> {W} -> {S} -> {S}", "@ p x s = writeWordOffAddr# p 0# x s")
for k, t, eq in [("Int", I, "x ==# old"), ("Int8", "Int8#", "x ==# old"), ("Int16", "Int16#", "x ==# old"), ("Int32", "Int32#", "x ==# old"), ("Int64", "Int64#", "x ==# old")]:
    item(f"cas{k}Array#", f"{M} -> {I} -> {t} -> {t} -> {S} -> (# {S}, {t} #)",
         f"@ a i old new s = case read{k}Array# a i s of", f"  (# t, x #) -> case {eq} of 0# -> (# t, x #); _ -> case write{k}Array# a i new t of u -> (# u, x #)")
for k, t, eq in [("Addr", A, "eqAddr# x old"), ("Word", W, "eqWord# x old")] + [(f"Word{b}", f"Word{b}#", "eqWord# x old") for b in (8, 16, 32, 64)]:
    item(f"atomicCas{k}Addr#", f"{A} -> {t} -> {t} -> {S} -> (# {S}, {t} #)",
         f"@ p old new s = case read{k}OffAddr# p 0# s of", f"  (# t, x #) -> case {eq} of 0# -> (# t, x #); _ -> case write{k}OffAddr# p 0# new t of u -> (# u, x #)")
for k, t in [("Addr", A), ("Word", W)]:
    item(f"atomicExchange{k}Addr#", f"{A} -> {t} -> {S} -> (# {S}, {t} #)", f"@ p new s = case read{k}OffAddr# p 0# s of (# t, x #) -> case write{k}OffAddr# p 0# new t of u -> (# u, x #)")

# ----- arrays of pointers -----

prim("same#", "c:hs_same", f"a -> a -> {S} -> (# {S}, {I} #)", False)
prim("cloneA#", "c:hs_clone_array", f"Array# a -> {I} -> {I} -> {S} -> (# {S}, MutableArray# s a #)", False)
prim("copyA#", "c:hs_copy_array", f"Array# a -> {I} -> MutableArray# s a -> {I} -> {I} -> {S} -> (# {S}, {I} #)", False)
prim("put#", "write_array", f"MutableArray# s a -> {I} -> a -> {S} -> (# {S}, () #)", False)
for v, Ar, Ma in [("", "Array# a", "MutableArray# s a"), ("Small", "SmallArray# a", "SmallMutableArray# s a")]:
    A_ = f"{v}Array"
    Mu = "MutableArray" if not v else "SmallMutableArray"
    prim(f"new{A_}#", "new_array", f"{I} -> a -> {S} -> (# {S}, {Ma} #)")
    prim(f"read{A_}#", "read_array", f"{Ma} -> {I} -> {S} -> (# {S}, a #)")
    item(f"write{A_}#", f"{Ma} -> {I} -> a -> {S} -> {S}", "@ a i x s = case put# a i x s of (# t, _ #) -> t")
    prim(f"index{A_}#", "index_array", f"{Ar} -> {I} -> (# a #)")
    prim(f"sizeof{A_}#", "size_array", f"{Ar} -> {I}")
    prim(f"sizeof{Mu}#", "size_array", f"{Ma} -> {I}")
    item(f"unsafeFreeze{A_}#", f"{Ma} -> {S} -> (# {S}, {Ar} #)", "@ a s = (# s, unsafeFreeze# a #)")
    item(f"unsafeThaw{A_}#", f"{Ar} -> {S} -> (# {S}, {Ma} #)", "@ a s = (# s, unsafeThaw# a #)")
    item(f"copy{A_}#", f"{Ar} -> {I} -> {Ma} -> {I} -> {I} -> {S} -> {S}", "@ a i b j n s = case copyA# a i b j n s of (# t, _ #) -> t")
    item(f"copy{Mu}#", f"{Ma} -> {I} -> {Ma} -> {I} -> {I} -> {S} -> {S}", "@ a i b j n s = case copyA# (unsafeFreeze# a) i b j n s of (# t, _ #) -> t")
    item(f"clone{A_}#", f"{Ar} -> {I} -> {I} -> {Ar}", "@ a i n = case cloneA# a i n world# of (# _, b #) -> unsafeFreeze# b")
    item(f"clone{Mu}#", f"{Ma} -> {I} -> {I} -> {S} -> (# {S}, {Ma} #)", "@ a i n s = cloneA# (unsafeFreeze# a) i n s")
    item(f"freeze{A_}#", f"{Ma} -> {I} -> {I} -> {S} -> (# {S}, {Ar} #)", "@ a i n s = case cloneA# (unsafeFreeze# a) i n s of (# t, b #) -> (# t, unsafeFreeze# b #)")
    item(f"thaw{A_}#", f"{Ar} -> {I} -> {I} -> {S} -> (# {S}, {Ma} #)", "@ a i n s = cloneA# a i n s")
    item(f"cas{A_}#", f"{Ma} -> {I} -> a -> a -> {S} -> (# {S}, {I}, a #)",
         f"@ a i old new s = case read{A_}# a i s of", "  (# t, x #) -> case same# x old t of", f"    (# u, 0# #) -> (# u, 1#, x #)", f"    (# u, _ #) -> case write{A_}# a i new u of v -> (# v, 0#, new #)")
item("getSizeofSmallMutableArray#", f"SmallMutableArray# s a -> {S} -> (# {S}, {I} #)", "@ a s = case sizeofSmallMutableArray# a of n -> (# s, n #)")
item("shrinkSmallMutableArray#", f"SmallMutableArray# s a -> {I} -> {S} -> {S}", "@ a n s = case shrinkA# a n s of (# t, _ #) -> t")

# ----- variables -----

prim("newMutVar#", "new_mutvar", f"a -> {S} -> (# {S}, MutVar# s a #)")
prim("readMutVar#", "read_mutvar", f"MutVar# s a -> {S} -> (# {S}, a #)")
prim("setV#", "write_mutvar", f"MutVar# s a -> a -> {S} -> (# {S}, () #)", False)
item("writeMutVar#", f"MutVar# s a -> a -> {S} -> {S}", "@ v x s = case setV# v x s of (# t, _ #) -> t")
item("atomicSwapMutVar#", f"MutVar# s a -> a -> {S} -> (# {S}, a #)", "@ v x s = case readMutVar# v s of (# t, y #) -> case writeMutVar# v x t of u -> (# u, y #)")
# `hold#` stops the switching of threads.
item("atomicModifyMutVar2#", f"MutVar# s a -> (a -> c) -> {S} -> (# {S}, a, c #)",
     "@ v f s = case hold# 1# s of",
     "  (# s1, _ #) -> case readMutVar# v s1 of",
     "    (# s2, x #) ->",
     "      let r = f x",
     "       in case writeMutVar# v (case unsafeCoerce# r of (a, _) -> a) s2 of",
     "            s3 -> case hold# 0# s3 of (# s4, _ #) -> (# s4, x, r #)")
item("atomicModifyMutVar_#", f"MutVar# s a -> (a -> a) -> {S} -> (# {S}, a, a #)",
     "@ v f s = case hold# 1# s of",
     "  (# s1, _ #) -> case readMutVar# v s1 of",
     "    (# s2, x #) ->",
     "      let r = f x",
     "       in case writeMutVar# v r s2 of s3 -> case hold# 0# s3 of (# s4, _ #) -> (# s4, x, r #)")
item("casMutVar#", f"MutVar# s a -> a -> a -> {S} -> (# {S}, {I}, a #)",
     "@ v old new s = case readMutVar# v s of",
     "  (# t, x #) -> case same# x old t of",
     "    (# u, 0# #) -> (# u, 1#, x #)",
     "    (# u, _ #) -> case writeMutVar# v new u of w -> (# w, 0#, new #)")
item("reallyUnsafePtrEquality#", f"a -> b -> {I}", "@ a b = case same# a (unsafeCoerce# b) world# of (# _, r #) -> r")
for n, t in [("ByteArray", B), ("MutableByteArray", M), ("Array", "Array# a"), ("MutableArray", "MutableArray# s a"), ("SmallArray", "SmallArray# a"),
             ("SmallMutableArray", "SmallMutableArray# s a"), ("MutVar", "MutVar# s a"), ("TVar", "TVar# s a"), ("MVar", "MVar# s a"), ("PromptTag", "PromptTag# a"), ("IOPort", "IOPort# s a")]:
    prim(f"same{n}#", "ptr_eq", f"{t} -> {t} -> {I}")

# ----- exceptions, threads and the rest -----

R = "State# RealWorld"
IO = f"({R} -> (# {R}, a #))"
prim("catch#", "catch", f"{IO} -> (b -> {R} -> (# {R}, a #)) -> {R} -> (# {R}, a #)")
item("raiseIO#", f"a -> {R} -> (# {R}, b #)", "@ e s = case raise# e of (# x #) -> (# s, x #)")
item("raiseDivZero#", "(# #) -> b", "@ _ = raise# (toException DivideByZero)")
item("raiseOverflow#", "(# #) -> b", "@ _ = raise# (toException Overflow)")
item("raiseUnderflow#", "(# #) -> b", "@ _ = raise# (toException Underflow)")
for n, k in [("unmaskAsyncExceptions", 0), ("maskAsyncExceptions", 1), ("maskUninterruptible", 2)]:
    item(f"{n}#", f"{IO} -> {R} -> (# {R}, a #)", f"@ io s = unIO (withMask {k} (IO io)) s")
item("getMaskingState#", f"{R} -> (# {R}, {I} #)", "@ s = case getMask# s of (# t, n #) -> case n of 0# -> (# t, 0# #); 1# -> (# t, 2# #); _ -> (# t, 1# #)")
item("fork#", f"{IO} -> {R} -> (# {R}, ThreadId# #)", "@ io s = C.fork# (\\t -> case io t of (# u, _ #) -> (# u, () #)) s")
item("forkOn#", f"{I} -> {IO} -> {R} -> (# {R}, ThreadId# #)", "@ _ io s = fork# io s")
item("killThread#", f"ThreadId# -> a -> {R} -> {R}", "@ t e s = case C.throwTo# t (unsafeCoerce# e) s of (# u, _ #) -> u")
prim("myThreadId#", "c:hs_my_thread", f"{R} -> (# {R}, ThreadId# #)")
item("yield#", f"{R} -> {R}", "@ s = case C.yield# s of (# t, _ #) -> t")
item("delay#", f"{I} -> {S} -> {S}", "@ n s = case C.delay# n s of (# t, _ #) -> t")
item("labelThread#", f"ThreadId# -> {B} -> {R} -> {R}", "@ _ _ s = s")
item("isCurrentThreadBound#", f"{R} -> (# {R}, {I} #)", "@ s = (# s, 1# #)")
item("noDuplicate#", f"{S} -> {S}", "@ s = s")
prim("newMVar#", "c:hs_new_mvar", f"{S} -> (# {S}, MVar# s a #)")
prim("takeMVar#", "c:hs_take_mvar", f"MVar# s a -> {S} -> (# {S}, a #)")
prim("readMVar#", "c:hs_read_mvar", f"MVar# s a -> {S} -> (# {S}, a #)")
item("putMVar#", f"MVar# s a -> a -> {S} -> {S}", "@ m x s = case C.putMVar# m x s of (# t, _ #) -> t")
prim("tryPutMVar#", "c:hs_try_put_mvar", f"MVar# s a -> a -> {S} -> (# {S}, {I} #)")
none = 'errorWithoutStackTrace "nothing"'
item("tryTakeMVar#", f"MVar# s a -> {S} -> (# {S}, {I}, a #)",
     "@ m s = case C.fullMVar# m s of", f"  (# t, 0# #) -> (# t, 0#, {none} #)", "  (# t, _ #) -> case takeMVar# m t of (# u, x #) -> (# u, 1#, x #)")
item("tryReadMVar#", f"MVar# s a -> {S} -> (# {S}, {I}, a #)",
     "@ m s = case C.fullMVar# m s of", f"  (# t, 0# #) -> (# t, 0#, {none} #)", "  (# t, _ #) -> case readMVar# m t of (# u, x #) -> (# u, 1#, x #)")
item("isEmptyMVar#", f"MVar# s a -> {S} -> (# {S}, {I} #)", "@ m s = case C.fullMVar# m s of (# t, n #) -> (# t, n ==# 0# #)")
item("atomically#", f"{IO} -> {R} -> (# {R}, a #)", "@ m s = unIO (C.atomically (C.STM (IO m))) s")
item("retry#", f"{R} -> (# {R}, a #)", "@ s = case C.retry of C.STM (IO m) -> m s")
item("catchRetry#", f"{IO} -> {IO} -> {R} -> (# {R}, a #)", "@ a b s = case C.orElse (C.STM (IO a)) (C.STM (IO b)) of C.STM (IO m) -> m s")
item("catchSTM#", f"{IO} -> (b -> {R} -> (# {R}, a #)) -> {R} -> (# {R}, a #)",
     "@ a h s = case C.catchSTM (C.STM (IO a)) (\\e -> C.STM (IO (h (unsafeCoerce# (e :: SomeException))))) of C.STM (IO m) -> m s")
prim("newTVar#", "new_mutvar", f"a -> {S} -> (# {S}, TVar# s a #)")
prim("readTVar#", "read_mutvar", f"TVar# s a -> {S} -> (# {S}, a #)")
prim("readTVarIO#", "read_mutvar", f"TVar# s a -> {S} -> (# {S}, a #)")
item("writeTVar#", f"TVar# s a -> a -> {S} -> {S}", "@ v x s = case C.writeTVar (C.TVar (IORef (STRef v))) x of C.STM (IO m) -> case m s of (# t, _ #) -> t")
prim("touchO#", "touch", f"a -> {S} -> (# {S}, () #)", False)
item("touch#", f"a -> {S} -> {S}", "@ x s = case touchO# x s of (# t, _ #) -> t")
item("keepAlive#", f"a -> {S} -> ({S} -> b) -> b", "@ x s f = case f s of r -> case touch# x world# of _ -> r")
item("seq#", f"a -> {S} -> (# {S}, a #)", "@ !a s = (# s, a #)")
item("spark#", f"a -> {S} -> (# {S}, a #)", "@ a s = (# s, a #)")
item("par#", f"a -> {I}", "@ _ = 1#")
item("getSpark#", f"{S} -> (# {S}, {I}, a #)", f"@ s = (# s, 0#, {none} #)")
item("numSparks#", f"{S} -> (# {S}, {I} #)", "@ s = (# s, 0# #)")
item("traceEvent#", f"{A} -> {S} -> {S}", "@ _ s = s")
item("traceMarker#", f"{A} -> {S} -> {S}", "@ _ s = s")
item("traceBinaryEvent#", f"{A} -> {I} -> {S} -> {S}", "@ _ _ s = s")
item("getCCSOf#", f"a -> {S} -> (# {S}, {A} #)", "@ _ s = (# s, nullAddr# #)")
item("getCurrentCCS#", f"a -> {S} -> (# {S}, {A} #)", "@ _ s = (# s, nullAddr# #)")
item("clearCCS#", f"({S} -> (# {S}, a #)) -> {S} -> (# {S}, a #)", "@ f s = f s")
for k, t in [("Addr", A), ("ByteArray", B), ("MutableByteArray", M)]:
    for i in range(4):
        item(f"prefetch{k}{i}#", f"{t} -> {I} -> {S} -> {S}", "@ _ _ s = s")
for i in range(4):
    item(f"prefetchValue{i}#", f"a -> {S} -> {S}", "@ _ s = s")
prim("makeStablePtr#", "c:hs_new_stable_ptr", f"a -> {R} -> (# {R}, {SP} #)")
prim("deRefStablePtr#", "c:hs_deref_stable_ptr", f"{SP} -> {R} -> (# {R}, a #)")
prim("freeSP#", "c:hs_free_stable_ptr", f"{SP} -> {R} -> (# {R}, {I} #)", False)
item("freeStablePtr#", f"{SP} -> {R} -> {R}", "@ p s = case freeSP# p s of (# t, _ #) -> t")
item("eqStablePtr#", f"{SP} -> {SP} -> {I}", "@ a b = eqAddr# a b")
prim("stable#", "c:hs_stable_name", f"a -> {R} -> (# {R}, {I} #)", False)
item("makeStableName#", f"a -> {R} -> (# {R}, StableName# a #)", "@ x s = case stable# x s of (# t, n #) -> (# t, StableName# n x #)")
item("stableNameToInt#", f"StableName# a -> {I}", "@ (StableName# n _) = n")
item("eqStableName#", f"StableName# a -> StableName# b -> {I}", "@ (StableName# a _) (StableName# b _) = a ==# b")
item("mkWeak#", f"k -> v -> ({R} -> (# {R}, c #)) -> {R} -> (# {R}, Weak# v #)", "@ _ v f s = newMutVar# (Alive v (\\t -> case f t of (# u, _ #) -> (# u, () #))) s")
item("mkWeakNoFinalizer#", f"k -> v -> {R} -> (# {R}, Weak# v #)", "@ _ v s = newMutVar# (Alive v (\\t -> (# t, () #))) s")
item("deRefWeak#", f"Weak# a -> {R} -> (# {R}, {I}, a #)", "@ w s = case readMutVar# w s of", "  (# t, Alive v _ #) -> (# t, 1#, v #)", f"  (# t, Dead #) -> (# t, 0#, {none} #)")
item("finalizeWeak#", f"Weak# a -> {R} -> (# {R}, {I}, {R} -> (# {R}, b #) #)",
     "@ w s = case readMutVar# w s of", "  (# t, Alive _ f #) -> case writeMutVar# w Dead t of u -> (# u, 1#, unsafeCoerce# f #)", f"  (# t, Dead #) -> (# t, 0#, {none} #)")
item("proxy#", "Proxy# a", "@ = Proxy#")
item("void#", "(# #)", "@ = (# #)")
item("realWorld#", R, "@ = world#")
item("dataToTagSmall#", f"a -> {I}", "@ a = dataToTag# a")
item("dataToTagLarge#", f"a -> {I}", "@ a = dataToTag# a")
item("leftSection", "(a -> b) -> a -> b", "@ f x = f x")
item("rightSection", "(a -> b -> c) -> b -> a -> c", "@ f y x = f x y")

# Those that are ours under the same name.
own = """(+#) (-#) (*#) quotInt# remInt# negateInt# (==#) (/=#) (<#) (<=#) (>#) (>=#) andI# orI# xorI# notI# int2Word# word2Int# ord# chr#
timesWord# plusWord# minusWord# quotWord# remWord# eqWord# ltWord# leWord# eqChar# neChar# ltChar# leChar# gtChar# geChar# (+##) (-##) (*##) (/##)
negateDouble# fabsDouble# sqrtDouble# (==##) (/=##) (<##) (<=##) (>##) (>=##) int2Double# double2Int# float2Double# double2Float# expDouble#
expm1Double# logDouble# log1pDouble# sinDouble# cosDouble# tanDouble# asinDouble# acosDouble# atanDouble# sinhDouble# coshDouble# tanhDouble#
asinhDouble# acoshDouble# atanhDouble# indexCharOffAddr# raise# dataToTag# tagToEnum# unsafeCoerce# seq coerce plusAddr# minusAddr# eqAddr# ltAddr# leAddr#
addr2Int# int2Addr#""".split()
types = """Int# Word# Char# Double# Float# Addr# Array# ByteArray# State# RealWorld MutVar# MutableArray# MutableByteArray# SmallArray# SmallMutableArray#
MVar# TVar# IOPort# PromptTag# ThreadId# StablePtr# StableName# Weak# Proxy# Int8# Int16# Int32# Int64# Word8# Word16# Word32# Word64# BCO Compact#
StackSnapshot# TYPE CONSTRAINT FUN""".split()
head = f"""{{-# LANGUAGE BangPatterns #-}}
{{-# LANGUAGE MagicHash #-}}
{{-# LANGUAGE NoImplicitPrelude #-}}
{{-# LANGUAGE UnboxedTuples #-}}

-- | GHC's primitive operations. Written by tools/gen-prim.py.
--
-- `(# State# s, a #)` is the same as our `Ret# a`, so most operations with an
-- effect are ours with another type. Arguments that only tell types apart, such
-- as the `s` of `State# s`, are dropped.
module GHC.Prim
  ( {(',' + chr(10) + '    ').join(types + own + names)},
  )
where

import Shsc.Base hiding (Array#, MVar#, MutVar#, StableName#, World#, atomically, catch#, clz#, ctz#, indexArray#, newArray#, newMutVar#, popCnt#, readArray#, readMutVar#, sameMutVar#, sizeofArray#, writeArray#, writeMutVar#)
import qualified Shsc.Base as B
import Shsc.Base (Array#, World#)
import qualified Shsc.Conc as C
import Shsc.Foreign (addr2Int#, bytesAddr#, eqAddr#, int2Addr#, leAddr#, ltAddr#, minusAddr#, plusAddr#)

infixl 7 **##

type State# s = World#

type MutVar# s a = B.MutVar# a

type TVar# s a = B.MutVar# a

type MVar# s a = B.MVar# a

type IOPort# s a = B.MVar# a

type MutableArray# s a = MutArray# a

type SmallArray# a = Array# a

type SmallMutableArray# s a = MutArray# a

type MutableByteArray# s = MutByteArray#

type ThreadId# = Thread#

type StablePtr# a = Addr#

{chr(10).join(f"type {t}{b}# = {t}#{chr(10)}" for t in ("Int", "Word") for b in (8, 16, 32, 64))}
data StableName# a = StableName# Int# a

data WeakState v = Alive v (State# RealWorld -> (# State# RealWorld, () #)) | Dead

type Weak# v = B.MutVar# (WeakState v)

data Proxy# a = Proxy#

data PromptTag# a

data BCO

data Compact#

data StackSnapshot#

data TYPE r

data CONSTRAINT r

data FUN m a b
"""
root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
open(os.path.join(root, "lib/GHC/Prim.hs"), "w").write(head + "\n" + "\n\n".join(out) + "\n")

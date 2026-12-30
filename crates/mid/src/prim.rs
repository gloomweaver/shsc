//! Primitive operations, by the name used in `foreign import prim`.
macro_rules! prims {
    ($($v:ident $s:literal $effect:ident,)*) => {
        #[derive(Clone, Copy, PartialEq, Eq, Debug, Hash)]
        pub enum Op { $($v,)* /** C function; index into `Core::cfuns`. `*` calls the address that
                comes first, `&name` gives the address of something. */ C(u32),
            /** Address of an object that a session made earlier. */ Live(u64) }
        impl Op {
            /// Those without a parameter.
            pub const ALL: &'static [Op] = &[$(Op::$v,)*];
            /// The position in `ALL`.
            pub fn number(self) -> u8 {
                Op::ALL.iter().position(|o| *o == self).expect("not for code of a session") as u8
            }
            pub fn named(s: &str) -> Option<Op> {
                Some(match s { $($s => Op::$v,)* _ => return None })
            }
            pub fn effect(self) -> Effect {
                match self { $(Op::$v => Effect::$effect,)* Op::C(_) => Effect::CanFail, Op::Live(_) => Effect::Pure }
            }
        }
    };
}
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Effect {
    /// May be dropped, duplicated and moved.
    Pure,
    /// Pure, but may trap or be costly: never run speculatively.
    CanFail,
    /// Order matters; must run exactly once.
    Effect,
}
prims! {
    IntAdd "int_add" Pure, IntSub "int_sub" Pure, IntMul "int_mul" Pure,
    IntQuot "int_quot" CanFail, IntRem "int_rem" CanFail, IntNeg "int_neg" Pure,
    IntEq "int_eq" Pure, IntNe "int_ne" Pure, IntLt "int_lt" Pure, IntLe "int_le" Pure,
    IntGt "int_gt" Pure, IntGe "int_ge" Pure,
    IntAnd "int_and" Pure, IntOr "int_or" Pure, IntXor "int_xor" Pure, IntNot "int_not" Pure,
    IntShl "int_shl" Pure, IntSra "int_sra" Pure, IntSrl "int_srl" Pure,
    IntAddOv "int_add_ov" Pure, IntSubOv "int_sub_ov" Pure, IntMulOv "int_mul_ov" Pure,
    IntPopcnt "int_popcnt" Pure, IntClz "int_clz" Pure, IntCtz "int_ctz" Pure,
    IntBswap "int_bswap" Pure, IntBitrev "int_bitrev" Pure,
    IntMulHi "int_mulhi" Pure, WordMulHi "word_mulhi" Pure,
    NarrowS8 "narrow_s8" Pure, NarrowS16 "narrow_s16" Pure, NarrowS32 "narrow_s32" Pure,
    NarrowU8 "narrow_u8" Pure, NarrowU16 "narrow_u16" Pure, NarrowU32 "narrow_u32" Pure,
    WordQuot "word_quot" CanFail, WordRem "word_rem" CanFail,
    WordLt "word_lt" Pure, WordLe "word_le" Pure,
    Cast "cast" Pure, UnsafeCoerce "unsafe_coerce" Pure,
    DoubleAdd "double_add" Pure, DoubleSub "double_sub" Pure, DoubleMul "double_mul" Pure,
    DoubleDiv "double_div" Pure, DoubleNeg "double_neg" Pure, DoubleAbs "double_abs" Pure,
    DoubleSqrt "double_sqrt" Pure,
    DoubleEq "double_eq" Pure, DoubleNe "double_ne" Pure, DoubleLt "double_lt" Pure,
    DoubleLe "double_le" Pure, DoubleGt "double_gt" Pure, DoubleGe "double_ge" Pure,
    IntToDouble "int_to_double" Pure, WordToDouble "word_to_double" Pure, DoubleToInt "double_to_int" Pure,
    FloatToDouble "float_to_double" Pure, DoubleToFloat "double_to_float" Pure,
    DoubleBits "double_bits" Pure, DoubleFromBits "double_from_bits" Pure,
    IndexU8 "index_u8" CanFail, DataToTag "data_to_tag" CanFail,
    Raise "raise" CanFail, Catch "catch" Effect, World "world" Pure,
    NewMutVar "new_mutvar" Effect, ReadMutVar "read_mutvar" Effect, WriteMutVar "write_mutvar" Effect,
    PtrEq "ptr_eq" Pure,
    NewArray "new_array" Effect, ReadArray "read_array" Effect, WriteArray "write_array" Effect,
    IndexArray "index_array" CanFail, SizeArray "size_array" CanFail, SizeBytes "size_bytes" CanFail,
    BytesReadI64 "bytes_read_i64" Effect, BytesWriteI64 "bytes_write_i64" Effect,
    BytesReadF64 "bytes_read_f64" Effect, BytesWriteF64 "bytes_write_f64" Effect,
    BytesReadU8 "bytes_read_u8" Effect, BytesWriteU8 "bytes_write_u8" Effect,
    AddrReadI8 "addr_read_i8" Effect, AddrReadU8 "addr_read_u8" Effect,
    AddrReadI16 "addr_read_i16" Effect, AddrReadU16 "addr_read_u16" Effect,
    AddrReadI32 "addr_read_i32" Effect, AddrReadU32 "addr_read_u32" Effect,
    AddrRead64 "addr_read_64" Effect, AddrReadF32 "addr_read_f32" Effect,
    AddrWrite8 "addr_write_8" Effect, AddrWrite16 "addr_write_16" Effect,
    AddrWrite32 "addr_write_32" Effect, AddrWrite64 "addr_write_64" Effect,
    AddrWriteF32 "addr_write_f32" Effect,
    /* Its object stays alive until here. */ Touch "touch" Effect,
}

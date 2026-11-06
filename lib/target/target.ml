(* Description of the target platform: sizes and alignments of scalar types,
   the types behind size_t and friends, and the layout rules for
   bit-fields. *)

type int_kind =
  | Char | Schar | Uchar
  | Short | Ushort
  | Int | Uint
  | Long | Ulong
  | Llong | Ullong

type float_kind =
  | Float
  | Double
  | Ldouble

type scalar = {
  size: int;
  align: int;
}

(* Representation of __builtin_va_list *)
type va_list =
  | Va_char_ptr                 (* char * *)
  | Va_void_ptr                 (* void * *)
  | Va_x86_64                   (* struct __va_list_tag[1] *)
  | Va_aarch64                  (* struct __va_list, AAPCS64 *)
  | Va_arm                      (* struct __va_list { void *__ap; }, AAPCS *)

(* The format of long double *)
type long_double_format =
  | Ld_double                   (* IEEE binary64, as double *)
  | Ld_x87                      (* x87 80-bit extended precision *)
  | Ld_binary128                (* IEEE binary128 *)

type bitfield_layout =
  (* The GCC / Itanium rules: a bit-field is placed at the next bit,
     unless it would not fit in a storage unit of its type starting at an
     offset aligned for its type. [unnamed_bitfields_align] is true when the
     type of unnamed (including zero-width) bit-fields contributes to the
     alignment of the struct, as in the ARM ABIs. *)
  | Bitfields_itanium of { unnamed_bitfields_align: bool }
  (* The MSVC rules: consecutive bit-fields share a storage unit only when
     their types have the same size. *)
  | Bitfields_ms

type t = {
  name: string;
  description: string;
  char_signed: bool;
  short: scalar;
  int: scalar;
  long: scalar;
  long_long: scalar;
  pointer: scalar;
  float: scalar;
  double: scalar;
  long_double: scalar;
  long_double_format: long_double_format;
  (* FLT_EVAL_METHOD: 0, or 2 when the operations are evaluated in long
     double (x87) *)
  flt_eval_method: int;
  size_t: int_kind;
  ptrdiff_t: int_kind;
  wchar_t: int_kind;
  wint_t: int_kind;
  char16_t: int_kind;
  char32_t: int_kind;
  va_list: va_list;
  bitfields: bitfield_layout;
  (* architecture and system specific predefined macros; the macros
     describing the scalar types are derived from the fields above *)
  macros: (string * string) list;
}

let linux = [
  "__linux__", "1"; "__linux", "1"; "__gnu_linux__", "1";
  "__unix__", "1"; "__unix", "1"; "__ELF__", "1";
]

let s size align = { size; align }

let x86_64_linux = {
  name = "x86_64-linux";
  description = "x86-64 System V (LP64)";
  char_signed = true;
  short = s 2 2; int = s 4 4; long = s 8 8; long_long = s 8 8;
  pointer = s 8 8;
  float = s 4 4; double = s 8 8; long_double = s 16 16;
  long_double_format = Ld_x87; flt_eval_method = 0;
  size_t = Ulong; ptrdiff_t = Long; wchar_t = Int; wint_t = Uint;
  char16_t = Ushort; char32_t = Uint;
  va_list = Va_x86_64;
  bitfields = Bitfields_itanium { unnamed_bitfields_align = false };
  macros = ["__x86_64__", "1"; "__x86_64", "1"; "__amd64__", "1"; "__amd64", "1"] @ linux;
}

let i386_linux = {
  x86_64_linux with
  name = "i386-linux";
  description = "i386 System V (ILP32)";
  long = s 4 4; long_long = s 8 4;
  pointer = s 4 4;
  double = s 8 4; long_double = s 12 4;
  flt_eval_method = 2;
  size_t = Uint; ptrdiff_t = Int;
  va_list = Va_char_ptr;
  macros = ["__i386__", "1"; "__i386", "1"; "i386", "1"] @ linux;
}

let aarch64_linux = {
  x86_64_linux with
  name = "aarch64-linux";
  description = "AArch64 AAPCS64 (LP64)";
  char_signed = false;
  long_double_format = Ld_binary128;
  wchar_t = Uint;
  va_list = Va_aarch64;
  bitfields = Bitfields_itanium { unnamed_bitfields_align = true };
  macros = ["__aarch64__", "1"] @ linux;
}

let arm_linux = {
  aarch64_linux with
  name = "arm-linux";
  description = "32-bit ARM EABI (ILP32)";
  long = s 4 4; pointer = s 4 4;
  long_double = s 8 8; long_double_format = Ld_double;
  size_t = Uint; ptrdiff_t = Int;
  va_list = Va_arm;
  macros = ["__arm__", "1"; "__ARM_EABI__", "1"; "__ARM_PCS_VFP", "1"] @ linux;
}

let riscv64_linux = {
  x86_64_linux with
  name = "riscv64-linux";
  description = "RISC-V LP64D";
  char_signed = false;
  long_double_format = Ld_binary128;
  va_list = Va_void_ptr;
  macros = ["__riscv", "1"; "__riscv_xlen", "64"] @ linux;
}

let x86_64_windows = {
  x86_64_linux with
  name = "x86_64-windows";
  description = "x86-64 Windows, MSVC ABI (LLP64)";
  long = s 4 4;
  long_double = s 8 8; long_double_format = Ld_double;
  size_t = Ullong; ptrdiff_t = Llong; wchar_t = Ushort;
  va_list = Va_char_ptr;
  bitfields = Bitfields_ms;
  macros = ["_WIN32", "1"; "_WIN64", "1"; "_M_X64", "100"; "_M_AMD64", "100"];
}

(* MinGW-w64 (GCC): the LLP64 layout of Windows and its bit-fields
   (-mms-bitfields), with the x87 long double of GCC *)
let x86_64_mingw = {
  x86_64_windows with
  name = "x86_64-mingw";
  description = "x86-64 Windows, MinGW-w64 (LLP64)";
  long_double = s 16 16; long_double_format = Ld_x87;
  wint_t = Ushort;
  macros = ["_WIN32", "1"; "_WIN64", "1"; "__WIN32", "1"; "__WIN64", "1";
            "__WIN32__", "1"; "__WIN64__", "1"; "__WINNT", "1"; "__WINNT__", "1";
            "__MINGW32__", "1"; "__MINGW64__", "1"; "__MSVCRT__", "1"; "__SEH__", "1";
            "__x86_64__", "1"; "__x86_64", "1"; "__amd64__", "1"; "__amd64", "1";
            "WIN32", "1"; "WIN64", "1"; "WINNT", "1"; "_INTEGRAL_MAX_BITS", "64";
            "__USING_MCFGTHREAD__", "1";
            (* its headers need a GNU C (or MSVC): an old one, for fewer
               builtins, and without the inline functions of the headers *)
            "__GNUC__", "4"; "__GNUC_MINOR__", "2"; "__GNUC_PATCHLEVEL__", "1";
            "__NO_INLINE__", "1";
            (* as GCC: no typedef of __int128 by _mingw.h (commode has none) *)
            "__SIZEOF_INT128__", "16";
            "__declspec(x)", "__attribute__((x))";
            (* the calling conventions: GCC ignores them on x86-64 (they are
               attributes there, also after the * of pointers, as
               int (__cdecl *f)(void), which the grammar does not take) *)
            "__cdecl", ""; "_cdecl", ""; "__stdcall", ""; "_stdcall", "";
            "__fastcall", ""; "_fastcall", ""; "__thiscall", ""; "_thiscall", ""];
}

(* Emscripten's wasm32: its long double is binary128, aligned on 8 *)
let wasm32_emscripten = {
  x86_64_linux with
  name = "wasm32-emscripten";
  description = "WebAssembly, Emscripten (ILP32)";
  long = s 4 4; pointer = s 4 4;
  long_double = s 16 8; long_double_format = Ld_binary128;
  size_t = Ulong; ptrdiff_t = Long;
  va_list = Va_char_ptr;
  macros = ["__wasm", "1"; "__wasm__", "1"; "__wasm32", "1"; "__wasm32__", "1";
            "__EMSCRIPTEN__", "1"; "__ILP32__", "1"; "_ILP32", "1";
            "__unix__", "1"; "__unix", "1"; "unix", "1"];
}

let all = [
  x86_64_linux; i386_linux; aarch64_linux; arm_linux; riscv64_linux;
  x86_64_windows; x86_64_mingw; wasm32_emscripten;
]

let default = x86_64_linux

let find name = List.find_opt (fun t -> t.name = name) all

(* The target of the current elaboration *)
let current = ref default

let int_kind_scalar t = function
  | Char | Schar | Uchar -> s 1 1
  | Short | Ushort -> t.short
  | Int | Uint -> t.int
  | Long | Ulong -> t.long
  | Llong | Ullong -> t.long_long

let float_scalar t = function
  | Float -> t.float
  | Double -> t.double
  | Ldouble -> t.long_double

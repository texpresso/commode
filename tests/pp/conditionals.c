#define ONE 1
#define ZERO 0
#if ONE + 1 == 2 && !ZERO
ok_arith
#endif
#if -1 < 0u
wrong_unsigned
#else
ok_unsigned
#endif
#if defined ONE && defined(ZERO) && !defined UNDEFINED
ok_defined
#endif
#if UNDEFINED == 0
ok_undefined_is_zero
#endif
#if 'A' == 65 && '\n' == 10
ok_char
#endif
#if (2 || 1 / 0) && (0 && 1 / 0) == 0
ok_short_circuit
#endif
#if 0x10 == 16 && 010 == 8 && (1 ? 2 : 3) == 2 && (1 << 4) == 16
ok_misc
#endif
#ifdef ZERO
#  if ZERO
wrong_nested
#  elif ONE
ok_elif
#  else
wrong_else
#  endif
#endif
#ifndef ONE
wrong_ifndef
#endif
#if __has_include("include/guarded.h") && !__has_include(<nonexistent.h>)
ok_has_include
#endif
#if 0
#error not reported in skipped groups
'unterminated literal in a skipped group is fine
#endif

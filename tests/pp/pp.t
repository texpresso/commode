The preprocessor builds a lossless AST of each file (directives and text,
before any substitution), then expands it into a token stream. Outputs are
printed one line per source line of their expansion point.

The examples of the C11 standard (6.10.3.5), with their expected results:

  $ commode preprocess standard.c
  f(2 * (y+1)) + f(2 * (f(2 * (z[0])))) % f(2 * (0)) + t(1);
  f(2 * (2+(3,4)-0,1)) | f(2 * (~ 5)) & f(2 * (0,1))
  ^m(0,1);
  int i[] = { 1, 23, 4, 5, };
  char c[2][6] = { "hello", "" };
  printf("x" "1" "= %d, x" "2" "= %s", x1, x2);
  fputs("strncmp(\"abc\\0d\", \"abc\", '\\4') == 0"
  ": @\n", s);
  "vers2.h"
  "hello";
  "hello" ", world"
  int j[] = { 123, 45, 67, 89,
  10, 11, 12, };
  fprintf(stderr, "Flag");
  fprintf(stderr, "X = %d\n", x);
  puts("The first, second, and third items.");
  ((x>y)?puts("x>y"): printf("x is %d but y is %d", x, y));

Conditional directives:

  $ commode preprocess conditionals.c
  ok_arith
  ok_unsigned
  ok_defined
  ok_undefined_is_zero
  ok_char
  ok_short_circuit
  ok_misc
  ok_elif
  ok_has_include

GNU extensions, builtin macros and corner cases of rescanning:

  $ commode preprocess gnu.c
  fprintf(stderr, "a");
  fprintf(stderr, "b %d", 1);
  f(1, 2, 3);
  g(1);
  int id1 = 0, id2 = 1;
  after_pragma
  const char *where = "gnu.c"; int line = 10; int level = 0;
  foo baz bar
  self(1) 1
  1 f(2)
  f ( 3)

Includes: guards, #pragma once, #include_next, computed includes:

  $ commode preprocess -I include -isystem sys includes.c
  int guarded;
  int once;
  int level_in_header = 1;
  int level_next = 2;
  int done;

#line and __LINE__:

  $ commode preprocess lines.c
  int a = 1;
  int b = 100;
  int c = 200; const char *f = "renamed.c";
  int d =
  202;

Diagnostics:

  $ commode preprocess errors.c
  errors.c:1:1: error: macro name missing
  errors.c:2:1: error: macro names must be identifiers
  errors.c:3:1: error: duplicate macro parameter "x"
  errors.c:4:1: error: '#' is not followed by a macro parameter
  errors.c:5:1: error: '##' cannot appear at either end of a macro expansion
  errors.c:6:1: error: no macro name given in #undef directive
  errors.c:8:1: error: macro "two" requires 2 arguments, but only 1 given
  errors.c:9:1: error: macro "two" passed 3 arguments, but takes just 2
  errors.c:10:1: error: unterminated argument list invoking macro "two"
  errors.c:11:1: error: nonexistent.h: No such file or directory
  errors.c:12:1: error: missing expression
  errors.c:14:1: warning: #warning this is a warning
  errors.c:15:1: error: #error this is an error
  errors.c:16:1: error: #elif without #if
  errors.c:17:1: error: #endif without #if
  errors.c:18:1: error: invalid preprocessing directive #frobnicate
  errors.c:19:1: error: unterminated conditional directive
  two
  two
  two
  [1]

The AST, and the source reconstructed from it:

  $ commode preprocess -ast gnu.c
  1: #define eprintf(fmt, __VA_ARGS__)
  2: text, 2 lines, 12 tokens
  4: #define named(args)
  5: text, 1 line, 9 tokens
  6: #define opt(x, __VA_ARGS__)
  7: text, 4 lines, 36 tokens
  11: #define foo
  12: #define bar
  13: text, 1 line, 2 tokens
  14: #define self(x)
  15: text, 1 line, 4 tokens
  16: #define f(x)
  17: text, 1 line, 7 tokens
  18: #define EMPTY
  19: #define LPAREN
  20: #define call(m)
  21: text, 1 line, 4 tokens

  $ commode preprocess -roundtrip standard.c | diff - standard.c && echo identical
  identical

Explaining how a piece of text expands, for an IDE:

  $ commode preprocess -explain 17:20 standard.c
  t(t(g)(0) + t)
    defined as: #define t(a) a  (standard.c:12)
    argument a: t(g)(0) + t
      t(g)
        defined as: #define t(a) a  (standard.c:12)
        argument a: g
          g
            defined as: #define g f  (standard.c:7)
            substitution: f
          expands to: f
        substitution: f
        rescan:
          f(0)
            defined as: #define f(a) f(x * (a))  (standard.c:4)
            argument a: 0
            substitution: f(x * (0))
            rescan:
              x
                defined as: #define x 2  (standard.c:6)
                substitution: 2
      expands to: f(2 * (0)) + t
    substitution: f(2 * (0)) + t
    result: f(2 * (0)) + t

  $ commode preprocess -explain 47:1 standard.c
  xstr(INCFILE(2).h)
    defined as: #define xstr(s) str(s)  (standard.c:36)
    argument s: INCFILE(2).h
      INCFILE(2)
        defined as: #define INCFILE(n) vers ## n  (standard.c:39)
        argument n: 2
        substitution: vers2
      expands to: vers2.h
    substitution: str(vers2.h)
    rescan:
      str(vers2.h)
        defined as: #define str(s) # s  (standard.c:35)
        argument s: vers2.h
        substitution: "vers2.h"
    result: "vers2.h"

  $ commode preprocess -explain 3:2 gnu.c
  eprintf("b %d", 1)
    defined as: #define eprintf(fmt, ...) fprintf(stderr, fmt, ## __VA_ARGS__)  (gnu.c:1)
    argument fmt: "b %d"
    argument __VA_ARGS__: 1
    substitution: fprintf(stderr, "b %d", 1)
    result: fprintf(stderr, "b %d", 1)

  $ commode preprocess -explain 1:2 gnu.c
  gnu.c:1:2: 'define' is not expanded (directive line)

The origin of each output token:

  $ commode preprocess -origins incremental.c
  int          source incremental.c:3:1
  a            source incremental.c:3:5
  =            source incremental.c:3:7
  (            token 0 of the body of SQ, expanded at incremental.c:3:9
  (            token 1 of the body of SQ, expanded at incremental.c:3:9
  10           argument x of SQ at incremental.c:3:9, from token 0 of the body of N, expanded at incremental.c:3:12
  )            token 3 of the body of SQ, expanded at incremental.c:3:9
  *            token 4 of the body of SQ, expanded at incremental.c:3:9
  (            token 5 of the body of SQ, expanded at incremental.c:3:9
  10           argument x of SQ at incremental.c:3:9, from token 0 of the body of N, expanded at incremental.c:3:12
  )            token 7 of the body of SQ, expanded at incremental.c:3:9
  )            token 8 of the body of SQ, expanded at incremental.c:3:9
  ;            source incremental.c:3:14
  int          source incremental.c:4:1
  b            source incremental.c:4:5
  =            source incremental.c:4:7
  (            token 0 of the body of SQ, expanded at incremental.c:4:9
  (            token 1 of the body of SQ, expanded at incremental.c:4:9
  2            argument x of SQ at incremental.c:4:9, from source incremental.c:4:12
  )            token 3 of the body of SQ, expanded at incremental.c:4:9
  *            token 4 of the body of SQ, expanded at incremental.c:4:9
  (            token 5 of the body of SQ, expanded at incremental.c:4:9
  2            argument x of SQ at incremental.c:4:9, from source incremental.c:4:12
  )            token 7 of the body of SQ, expanded at incremental.c:4:9
  )            token 8 of the body of SQ, expanded at incremental.c:4:9
  ;            source incremental.c:4:14
  int          source incremental.c:5:1
  c            source incremental.c:5:5
  =            source incremental.c:5:7
  10           token 0 of the body of N, expanded at incremental.c:5:9
  ;            source incremental.c:5:10
  int          source incremental.c:6:1
  d            source incremental.c:6:5
  =            source incremental.c:6:7
  6            builtin __LINE__ at incremental.c:6:9
  ;            source incremental.c:6:17

Incremental preprocessing: after each edit, only the lines touched are
relexed, and only the text segments depending on what changed are expanded
again. Each result is compared with a fresh preprocessing (a difference
would be reported).

Adding a comment at the top only invalidates the use of __LINE__:

  $ commode preprocess -stats -edit '0:0:// header\n' incremental.c
  [reuse: 0/4 text segments, 0/0 includes]
  [reuse: 3/4 text segments, 0/0 includes]
  int a = ((10) * (10));
  int b = ((2) * (2));
  int c = 10;
  int d = 7;
Redefining N invalidates its users:

  $ commode preprocess -stats -edit '10:2:20' incremental.c
  [reuse: 0/4 text segments, 0/0 includes]
  [reuse: 2/4 text segments, 0/0 includes]
  int a = ((20) * (20));
  int b = ((2) * (2));
  int c = 20;
  int d = 6;

Random edits of a small project with headers give the same results as
preprocessing from scratch:

  $ ./random_edits.exe 1 300
  300 random edits: incremental results identical to fresh ones
  reuse rate above 50%: true
  $ ./random_edits.exe 2 300
  300 random edits: incremental results identical to fresh ones
  reuse rate above 50%: true

The rest of the pipeline consumes the token stream:

  $ commode elaborate program.c
  int guarded;
  struct config { /* size 16, align 8 */
    int width; /* offset 0 */
    long height; /* offset 8 */
  };
  int get_width(const struct config *c)
  {
    return c->width;
  }
  long get_height(const struct config *c)
  {
    return c->height;
  }
  int table[3] = { [0] = 1, [1] = 2, [2] = 3 };
  long biggest(const struct config *c)
  {
    return (long)((unsigned long)((long)get_width(c) > get_height(c) ? (long)get_width(c) : get_height(c)) + 12UL / 4UL);
  }

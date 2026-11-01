/* Untagged types get a reserved tag, anonymous members stay inline */
typedef struct { int x; } point;
typedef enum { RED, GREEN } color;
struct outer {
  int kind;
  union { int i; float f; };
  struct { char a, b; } named;
};
struct outer o = { .kind = 1, .i = 2, .named = { 'a', 'b' } };
int get(struct outer *p) { return p->i + p->named.a; }
void tags_in_conditions(int n) {
  /* the scope of a tag in a controlling expression is the statement */
  typedef int T;
  if (sizeof(enum { T = 1 })) n++;
  T x = n;
  while (x--) { struct S { int a; } s = { x }; n += s.a; }
}

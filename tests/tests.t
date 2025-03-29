  $ parser -std c11 -atomic-permissive-syntax < argument_scope.c
  $ parser -std c11 -atomic-permissive-syntax < atomic.c
  $ parser -std c11 -atomic-permissive-syntax < c11-noreturn.c
  $ parser -std c11 -atomic-permissive-syntax < c1x-alignas.c
  $ parser -std c11 -atomic-permissive-syntax < char-literal-printing.c
  $ parser -std c11 -atomic-permissive-syntax < c-namespace.c
  $ parser -std c11 -atomic-permissive-syntax < control-scope.c
  $ parser -std c11 -atomic-permissive-syntax < declarators.c
  $ parser -std c11 -atomic-permissive-syntax < designator.c
  $ parser -std c11 -atomic-permissive-syntax < expressions.c
  $ parser -std c11 -atomic-permissive-syntax < long-long-struct.c
  $ parser -std c11 -atomic-permissive-syntax < function-decls.c
  $ parser -std c11 -atomic-permissive-syntax < statements.c
  $ parser -std c11 -atomic-permissive-syntax < struct-recursion.c
  $ parser -std c11 -atomic-permissive-syntax < types.c
  $ parser -std c11 -atomic-permissive-syntax < local_typedef.c
  $ parser -std c11 -atomic-permissive-syntax < declaration_ambiguity.c
  $ parser -std c11 -atomic-permissive-syntax < declarator_visibility.c
  $ parser -std c11 -atomic-permissive-syntax < enum_shadows_typedef.c
  $ parser -std c11 -atomic-permissive-syntax < enum_constant_visibility.c
  $ parser -std c11 -atomic-permissive-syntax < namespaces.c
  $ parser -std c11 -atomic-permissive-syntax < local_scope.c
  $ parser -std c11 -atomic-permissive-syntax < block_scope.c
  $ parser -std c11 -atomic-permissive-syntax < if_scopes.c
  $ parser -std c11 -atomic-permissive-syntax < loop_scopes.c
  $ parser -std c11 -atomic-permissive-syntax < no_local_scope.c
  $ parser -std c11 -atomic-permissive-syntax < function_parameter_scope.c
  $ parser -std c11 -atomic-permissive-syntax < function_parameter_scope_extends.c
  $ parser -std c11 -atomic-permissive-syntax < dangling_else.c
SHOULD FAIL:
  $ parser -std c11 -atomic-permissive-syntax < dangling_else_misleading.fail.c
  Fatal error: exception C11parser.Parser.MenhirBasics.Error
  [2]
  $ parser -std c11 -atomic-permissive-syntax < dangling_else_lookahead.c
  $ parser -std c11 -atomic-permissive-syntax < dangling_else_lookahead.if.c
  $ parser -std c11 -atomic-permissive-syntax < parameter_declaration_ambiguity.c
  $ parser -std c11 -atomic-permissive-syntax < parameter_declaration_ambiguity.test.c
  $ parser -std c11 -atomic-permissive-syntax < bitfield_declaration_ambiguity.c
SHOULD FAIL (does not because we do not have a semantic analysis):
  $ parser -std c11 -atomic-permissive-syntax < bitfield_declaration_ambiguity.fail.c
  $ parser -std c11 -atomic-permissive-syntax < bitfield_declaration_ambiguity.ok.c
  $ parser -std c11 -atomic-permissive-syntax < atomic_parenthesis.c
  $ parser -std c11 -atomic-permissive-syntax < aligned_struct_c18.c
  $ ls *.c
  aligned_struct_c18.c
  argument_scope.c
  atomic.c
  atomic_parenthesis.c
  bitfield_declaration_ambiguity.c
  bitfield_declaration_ambiguity.fail.c
  bitfield_declaration_ambiguity.ok.c
  block_scope.c
  c-namespace.c
  c11-noreturn.c
  c1x-alignas.c
  char-literal-printing.c
  control-scope.c
  dangling_else.c
  dangling_else_lookahead.c
  dangling_else_lookahead.if.c
  dangling_else_misleading.fail.c
  declaration_ambiguity.c
  declarator_visibility.c
  declarators.c
  designator.c
  enum-trick.c
  enum.c
  enum_constant_visibility.c
  enum_shadows_typedef.c
  expressions.c
  function-decls.c
  function_parameter_scope.c
  function_parameter_scope_extends.c
  if_scopes.c
  local_scope.c
  local_typedef.c
  long-long-struct.c
  loop_scopes.c
  namespaces.c
  no_local_scope.c
  parameter_declaration_ambiguity.c
  parameter_declaration_ambiguity.test.c
  statements.c
  struct-recursion.c
  typedef_star.c
  types.c
  variable_star.c

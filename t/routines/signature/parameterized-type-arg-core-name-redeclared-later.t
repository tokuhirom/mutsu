use Test;

plan 2;

# A core type name used as a type argument before a later block rebinds it
# with a lexical constant is still the core type (#21606).
role R[::T] { method t { T.^name } }

sub e($x --> R[Int]) { $x }
{ my constant Int = Str; }

pass 'R[Int] before a block-scoped `my constant Int` compiles';
is R[Int].t, 'Int', 'the type argument is the core Int';

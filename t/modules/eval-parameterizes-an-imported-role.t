use Test;
use lib $?FILE.IO.parent(2).add('lib');
use EvalImportedRoleBase;
use EvalImportedRoleMore;

# `R[T]` in an EVAL parameterizes a role the calling code imported (#24603).

plan 5;

is LW[Str].new.a, 'Str', 'outside of an EVAL';
is EVAL('LW[Str].new.a'), 'Str', 'in an EVAL';
is EVAL('LV.new.a'), 'plain', 'a role with no parameter';
is EVAL('Row[Int].^name'), 'Array[Int]', 'an imported constant that names a type';
sub f { EVAL('my $r = LW[Int]; $r.new.a') }
is f(), 'Int', 'in a routine';

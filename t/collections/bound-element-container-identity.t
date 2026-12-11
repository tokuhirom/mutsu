use Test;
use nqp;

plan 13;

my @a;
@a[0] := 5;
ok @a[0] =:= 5, 'an array element bound to a value is that value';
is nqp::eqaddr(@a[0], 5), 1, 'nqp::eqaddr uses the same container identity';
ok 5 =:= (@a[0]), 'the raw element also works as the right operand';
nok @a[0] =:= 6, 'different bound values have different identities';

@a[1] = 5;
nok @a[1] =:= 5, 'assignment puts the value in an element container';
my $source = 5;
@a[2] := $source;
nok @a[2] =:= 5, 'binding to a scalar retains the original container';

my %h;
%h<key> := 'text';
ok %h<key> =:= 'text', 'a hash element can be bound directly to a value';
my $pair = other => 5;
%h<other> := $pair.value;
ok %h<other> =:= $pair.value, 'the value of a Pair retains its identity through a binding';
my $writable-pair = other => $source;
nok @a[0] =:= $writable-pair.value, 'a bound value differs from a Scalar holding that value';
ok @a[2] =:= $writable-pair.value, 'binding to a Scalar preserves its identity';

nok @a[9] =:= Any, 'a missing slot is distinct from the Any type object';
is @a.elems, 3, 'the comparison does not vivify a missing slot';
ok (1, 2)[1] =:= 2, 'a List subscript reads a value directly';

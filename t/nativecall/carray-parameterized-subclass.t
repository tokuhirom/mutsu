use Test;
use NativeCall;
use nqp;

# #22932: `class Plain is CArray[int32]` inherited from a bare
# `CArray[int32]` package that lacked the methods `^parameterize` mixes in
# (`IntTypedCArray[int32]`), so `$p[1] = 7` reached the untyped base and was
# lost. The parent is now the mixin class, as in rakudo, and a positional op
# on an object with no element storage dies with rakudo's message.

plan 9;

class Plain is CArray[int32] { }

is Plain.^parents[0].^roles.map(*.^name).head,
    'NativeCall::Types::CArray::IntTypedCArray[int32]',
    'the parent carries the mixed-in role';
ok Plain.^parents[0] === CArray[int32], 'and is the parameterized type itself';
is Plain.^can('ASSIGN-POS').elems, CArray[int32].^can('ASSIGN-POS').elems,
    'the subclass inherits its positional methods';

my $p = Plain.new;
throws-like { $p[1] = 7 }, Exception,
    message => 'This type (Plain) does not support positional operations',
    'a store into the P6opaque subclass dies';
throws-like { $p.elems }, Exception,
    message => 'This type (Plain) does not support elems', 'so does .elems';

class Q { method store { nqp::bindpos_i(self, 1, 7) }; method count { nqp::elems(self) } }
throws-like { Q.new.store }, Exception,
    message => 'This type (Q) does not support positional operations',
    'nqp::bindpos_i on a plain object';
throws-like { Q.new.count }, Exception,
    message => 'This type (Q) does not support elems', 'nqp::elems on a plain object';

my $c = CArray[int32].new(1, 2, 3);
$c[1] = 20;
is $c.list, (1, 20, 3), 'the parameterized type itself still stores';
class MyStore is CArray[int32] { has $.seen; method ASSIGN-POS($i, $v) { $!seen = "$i=$v" } }
my $m = MyStore.new; $m[4] = 2;
is $m.seen, '4=2', 'a subclass\'s own ASSIGN-POS still wins';

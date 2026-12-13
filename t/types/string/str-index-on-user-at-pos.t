use Test;

# A `[...]` subscript on an instance whose class has its own `AT-POS` goes
# through CORE's `postcircumfix:<[ ]>`, which calls `AT-POS(pos.Int)`: a
# numeric string reaches `AT-POS` as its Int, any other string as the
# coercion's Failure (#21966). Before, a Str index was taken as a key.

plan 8;

class B { method AT-POS($i) is raw { $i } }

my $r = B.new["a"];
isa-ok $r, Failure, 'a non-numeric Str index reaches AT-POS as a Failure';
isa-ok $r.exception, X::Str::Numeric, 'the Failure of the Int coercion';
$r.so;    # handled

is B.new["3"], 3, 'a numeric Str index reaches AT-POS as its Int';
isa-ok B.new["3"], Int, 'an Int, not a Str';
is B.new["2.7"], 2, 'a fractional numeric Str truncates';
is B.new[1.5], 1, 'a fractional Real index truncates';
is B.new[4], 4, 'an Int index passes unchanged';

my class M { method AT-POS($i) { $i.^name } }
is (M.new but role { })["5"], 'Int', 'a mixin over such a class numifies too';

use v6;
use Test;

# A zero-argument method call on a plain Str / Int / Num / Rat / Bool is
# answered by the method table's row for it, straight from the call site
# (`vm_scalar_row_front`, `method_table::invoke_on_inert_scalar`). That path
# used to take only rows of the simplest handler kind, so `.Str` -- whose row
# also reads named arguments (`:superscript` on an Int) -- and the rows that
# bind only some argument values went through the full call every time. Each
# call below is repeated so the site's memo is filled and then used, and each
# answer is the one rakudo gives.

plan 10;

my @strs;
for |<a bc def>, 'é' -> $s {
    @strs.push: $s.Str for ^2;
}
is @strs.join(','), 'a,a,bc,bc,def,def,é,é', 'Str.Str';

my @ints;
@ints.push: $_.Str for 1, 22, -3, 2**70, 1, 22;
is @ints.join(','), '1,22,-3,1180591620717411303424,1,22', 'Int.Str';

my @nums;
@nums.push: $_.Str for 1.5e0, 0e0, -2.25e0, 1.5e0;
is @nums.join(','), '1.5,0,-2.25,1.5', 'Num.Str';

my @rats;
@rats.push: $_.Str for 1/2, 3/4, 1/3, 1/2;
is @rats.join(','), '0.5,0.75,0.333333,0.5', 'Rat.Str';

my @bools;
@bools.push: $_.Str for True, False, True;
is @bools.join(','), 'True,False,True', 'Bool.Str';

my @ss;
@ss.push: 42.Str(:superscript) for ^2;
@ss.push: 42.Str(:subscript);
@ss.push: 42.Str;
is @ss.join(','), '⁴²,⁴²,₄₂,42', 'Int.Str with and without its named arguments';

# Values of different kinds through one call site.
sub str-of($v) { $v.Str }
is (str-of($_) for 'x', 7, 2.5e0, 1/4, False, 'x', 7).join('|'),
    'x|7|2.5|0.25|False|x|7', 'one site, several receiver kinds';

my $topic-strs = '';
for <p q r> { $topic-strs ~= .Str }
is $topic-strs, 'pqr', '.Str on the topic';

my %h = a => 1, b => 2;
is %h.pairs.sort.map(*.key.Str).join(','), 'a,b', 'a Pair key';

class Shout is Str { method Str() { callsame().uc } }
is Shout.new(value => 'hey').Str, 'HEY', 'a Str subclass keeps its own Str';

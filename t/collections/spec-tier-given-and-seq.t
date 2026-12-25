# Bodies the specializing tier used to stop in: `do given` over types,
# `my @x = <a call that returns a Seq>` and `.isa` (ADR-23196 C3).
#
# `use Test` turns the direct sub calls of compiled bodies off, so this file
# prints its own TAP. Every shape runs often enough for its body to be compiled.
my $n = 0;
sub check($got, $want, $what) {
    $n++;
    say ($got eqv $want ?? 'ok' !! 'not ok') ~ " $n - $what";
    note "# got {$got.raku}, expected {$want.raku}" unless $got eqv $want;
}
sub many(&c) { my $last; $last = c() for ^300; $last }

# --- `do given` over types
sub twice($v) { $v * 2 }
sub kind($x, $k) {
    return do given $x {
        when Int { twice($k) }
        when Str { $k + 1 }
        when Whatever { 'whatever' }
        default { -$k }
    }
}
check many({ kind(1, 5) }), 10, 'a clause that calls';
check many({ kind('a', 5) }), 6, 'a clause that computes';
check many({ kind(Whatever, 5) }), 'whatever', 'a type object as the topic';
check many({ kind(1.5, 5) }), -5, 'default';
check (kind(1, 5), kind('a', 5), kind(Whatever, 5), kind(1.5, 5), kind([1], 5)).join(' '),
    '10 6 whatever -5 -5', 'mixed after compiling';

sub smiley($x) { return do given $x { when Numeric:D { twice($x) }; when Numeric:U { 'U' }; default { 'no' } } }
check many({ smiley(4) }), 8, 'a definite type';
check many({ smiley(Int) }), 'U', 'an undefined type';
check many({ smiley('s') }), 'no', 'neither';

sub tail($x) { do given $x { when Int { twice($x) }; default { 0 } } }
check many({ tail(3) }), 6, 'as the last statement';
sub used($x) { my $r = do given $x { when Int { twice($x) }; default { 0 } }; $r + 1 }
check many({ used(3) }), 7, 'its value used afterwards';
sub operand($x) { 100 + do given $x { when Int { twice($x) }; default { 0 } } }
check many({ operand(3) }), 106, 'with a value below it';

# The frame finishes what the compiled body cannot, and runs nothing twice.
my $calls = 0;
sub count($v) { $calls++; $v }
sub before($x) { my $a = count(1); return do given $x { when Int { count($a + 1) }; default { count(9) } } }
$calls = 0; check many({ before(3) }), 2, 'a call before the given';
check $calls, 600, 'each call made once';
$calls = 0; check many({ before([1, 2]) }), 9, 'a topic only the frame matches';
check $calls, 600, 'each call made once there too';

class Even { method ACCEPTS($v) { $v %% 2 } }
sub custom($x) { my $a = count(1); return do given $x { when Even { count('even') }; default { count('odd') } } }
$calls = 0; check many({ custom(4) }) ~ many({ custom(5) }), 'evenodd', "a class's own ACCEPTS";
check $calls, 1200, 'each call made once';

sub dies($x) { return do given $x { when Int { twice($x) }; default { die "no $x" } } }
check many({ dies(3) }), 6, 'a default that dies, not taken';
check (try { dies('q'); 'lived' }) // $!.message, 'no q', 'and taken';

sub thrower($v) { die "thrown $v" if $v > 299; $v }
sub through($x) { return do given $x { when Int { thrower($x) }; default { 0 } } }
my $seen = '';
for ^302 { $seen = (try { through($_) }) // $!.message }
check $seen, 'thrown 301', "a callee's exception passes through";

# `succeed` and `proceed` of a callee act on the running clause.
sub leaves { succeed 5 }
sub left($x) { return do given $x { when Int { leaves() }; default { 9 } } }
check many({ left(1) }), 5, "a callee's succeed";
sub goes-on { $calls++; proceed }
sub onward($x) { return do given $x { when Int { goes-on() }; when Str { 's' }; default { 9 } } }
$calls = 0; check many({ onward(1) }), 9, "a callee's proceed";
check $calls, 300, 'which runs its clause once';
sub onward-odd($x) { return do given $x { when Int { goes-on() }; when Even { count('even') }; default { 9 } } }
$calls = 0; check many({ onward-odd(4) }), 'even', 'proceed to a clause the frame tests';
check $calls, 600, 'without the earlier clause again';
sub last-one($x) { return do given $x { when Str { 1 }; default { goes-on() } } }
$calls = 0; many({ last-one(1) }); check $calls, 300, 'proceed out of default';

# The topic outside is untouched.
sub outer-topic($x) { twice($x) }
check (many({ $_ = 'mine'; tail(3); $_ })), 'mine', "the caller's topic";

multi pick(Int $d, $x, :$k = Whatever) { return do given $x { when Numeric:D { picked(:$d, :$x, :$k) }; when Whatever { 1 }; default { die 'no' } } }
multi picked(Int :$d!, :$k is copy = Whatever, Numeric:D :$x!) { if $k.isa(Whatever) { $k = [1, 2] }; $k[0] + $d * $x }
{ my @k = 7, 8; check many({ pick(2, 3, k => @k) }), 13, 'a multi that forwards by name'; }
check many({ pick(2, 3) }), 7, 'and its default';

# --- `my @x = <call>`
sub squares($k) { return (1 .. $k).map({ $_ * $_ }) }
sub nth($k, $i) { my @v = squares($k); return @v[$i] }
check many({ nth(4, 2) }), 9, 'an array of a map';
sub all-of($k) { my @v = squares($k); @v.push(0); @v }
check many({ all-of(3) }), [1, 4, 9, 0], 'a fresh array each time';
sub counted($k) { return (1 .. $k).map({ count($_) }) }
sub sum-of($k) { my $a = count(0); my @v = counted($k); return $a + @v[0] + @v[1] }
$calls = 0; check many({ sum-of(2) }), 3, 'a block with effects';
check $calls, 900, 'which runs once per element';
sub nested { return (1, 2).map({ [$_, $_ + 1] }) }
sub row($i) { my @v = nested(); @v[$i][1] }
check many({ row(1) }), 3, 'an array of arrays';
sub nils { return (1, 2).map({ Nil }) }
sub decayed { my @v = nils(); @v[0] }
check many({ decayed() }), Any, 'Nil elements decay';
sub empties { return (1, 2).map({ Empty }) }
sub none-left { my @v = empties(); @v.elems }
check many({ none-left() }), 0, 'Empty elements vanish';
sub gathered($k) { return gather { take $_ for ^$k } }
sub taken($k) { my @v = gathered($k); @v[$k - 1] }
check many({ taken(4) }), 3, 'a gather';
sub bad-block { return (1, 2).map({ die 'in block' if $calls > 100000; $_ }) }
sub reads-bad { my @v = bad-block(); @v[1] }
$calls = 0; many({ reads-bad() }); $calls = 100001;
check (try { reads-bad(); 'lived' }) // $!.message, 'in block', 'an exception of the block';
$calls = 0;
sub lazy-one { return (1 .. Inf).map({ $_ * 2 }) }
sub lazy-get { my @v = lazy-one(); @v[3] }
check many({ lazy-get() }), 8, 'a lazy list';
my $made;
sub remembered { $made = (1, 2).map({ $_ }); $made }
sub consumer { my @v = remembered(); @v[1] }
check consumer(), Any, 'a Seq held elsewhere too is used up';

# --- `.isa`
sub isa-of($v) { count(1); my $r = 0; if $v.isa(Whatever) { $r = 1 }; if $v.isa(Int) { $r = 2 }; if $v.isa(Array) { $r = 3 }; count($r) }
check many({ isa-of(5) }), 2, 'an Int';
check many({ isa-of([1]) }), 3, 'an Array';
check many({ isa-of('s') }), 0, 'a Str';
check many({ isa-of(Whatever) }), 1, 'a type object';
class Mine is Array { }
check many({ isa-of(Mine.new) }), 3, 'a subclass instance';
class Liar { method isa($t) { True } }
check many({ isa-of(Liar.new) }), 3, "a class's own isa";

say "1..$n";

use Test;

# A `with` whose block does not name its topic compiles without one: the block
# behaves as before.

plan 24;

sub plain($x) { my $r = 'none'; with $x { $r = 'ran' }; $r }
is plain(1), 'ran', 'defined: the block runs';
is plain(Int), 'none', 'undefined: it does not';

sub else-arm($x) { with $x { 'yes' } else { 'no' } }
is else-arm(0), 'yes', 'the block value is the routine value';
is else-arm(Any), 'no', 'else';

sub scoped($x) { my $v = 1; with $x { my $v = 2; $v++ }; $v }
is scoped(1), 1, 'a `my` in the block shadows the outer one';

sub outer-topic { my @r; for <a b> { my $o = $_; with 5 { @r.push: $o }; @r.push: $_ }; @r }
is outer-topic().join(','), 'a,a,b,b', 'the outer $_ is untouched';

sub names-topic($x) { with $x { "got $_" } }
is names-topic(3), 'got 3', 'interpolated topic';
sub method-on-topic($x) { with $x { .Str ~ '!' } }
is method-on-topic(3), '3!', 'implicit-topic method call';
sub closure-topic($x) { with $x { my &c = { $_ }; c() } }
is closure-topic(3), 3, 'a closure inside reads the topic';
sub regex-topic($x) { my $r = ''; with $x { $r = 'm' if /b/ }; $r }
is regex-topic('abc'), 'm', 'a bare regex matches the topic';
sub regex-interp($x) { my $r; with $x { $r = 'xbx'.subst(/$_/, '-') }; $r }
is regex-interp('b'), 'x-x', 'a regex that interpolates $_';
sub block-topic($x) { my $r; with $x { my $y = 'q'; { $r = $_ } }; $r }
is block-topic(7), 7, 'a nested bare block reads the topic';

sub last-if($x, $c) { my $n = 0; with $x { if $c { $n = 4 } }; $n }
is last-if(1, True), 4, 'if inside, taken';
is last-if(1, False), 0, 'if inside, not taken';

sub nested($x, $y) { my $r = ''; with $x { with $y { $r ~= 'in' }; $r ~= 'out' }; $r }
is nested(1, 2), 'inout', 'nested';
is nested(1, Nil), 'out', 'nested, inner undefined';

sub early($x) { with $x { return 'early' }; 'late' }
is early(1), 'early', 'return from the block';
sub looped { my $n = 0; for 1..5 -> $i { with $i { next if $i == 2; last if $i == 4; $n += $i } }; $n }
is looped(), 4, 'next and last through the block';

class E { has @.e; method m { my $t = 0; for ^@!e -> $i { with @!e[$i] { my %h = v => $i; $t += %h<v> } }; $t } }
is E.new(e => [1, Any, 3]).m, 2, 'an element condition and a hash in the block';

sub typed($x, $y) { my $r = 0; with $x { $r = 1 if $y ~~ Int:D; $r = 2 if $y !~~ Cool }; $r }
is typed(1, 5), 1, 'a type match in the block';
is typed(1, Any), 2, 'a negated type match in the block';

# The element a taken `with` tested is not the next topicalizer's topic.
{
    my %h = k => 1;
    my @l = 3;
    my $n = 0;
    with %h<k> { $n = 1 }
    my $y;
    $_ = 7 without $y;
    is $y, 7, 'the next `without` modifier writes its own topic back';
    with @l[0] { $n = 2 }
    given $y { $_ = 8 }
    is "$y @l[0] %h<k> $n", '8 3 1 2', 'and so does the next `given`';
    my %e;
    with %e<k> { $n = 3 } else { $_ = 9 }
    is %e<k>, 9, 'an `else` block still aliases the element';
}

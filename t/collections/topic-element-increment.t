use Test;

# A write to an element of `$_`, `++` and `--` included, writes the container the topicalizer was
# given, also when nothing else in the block reads `$_` by name.
plan 29;

{ my %h = a => 1; given %h { .<a>++ }; is-deeply %h, {a => 2}, 'given, .<a>++' }
{ my %h = a => 1; given %h { .<b>++ }; is-deeply %h, {a => 1, b => 1}, 'given, a new key' }
{ my %h = a => 1; given %h { ++.<a> }; is-deeply %h, {a => 2}, 'given, ++.<a>' }
{ my %h = a => 1; given %h { .<a>-- }; is-deeply %h, {a => 0}, 'given, .<a>--' }
{ my %h = a => 1; given %h { --$_<a> }; is-deeply %h, {a => 0}, 'given, --$_<a>' }
{ my %h = a => 1; .<a>++ given %h; is-deeply %h, {a => 2}, 'the given modifier' }
{ my %h = a => 1; with %h { .<a>++ }; is-deeply %h, {a => 2}, 'with' }
{ my %h = a => 1; given %h { (.<a>)++ }; is-deeply %h, {a => 2}, 'parentheses' }
{ my @a = 1, 2; given @a { .[0]++ }; is-deeply @a, [2, 2], 'given, .[0]++' }
{ my @a = 1, 2; given @a { .[*-1]++ }; is-deeply @a, [1, 3], 'given, .[*-1]++' }
{ my %h = a => {b => 1}; with %h<a> { .<b>++ }; is-deeply %h, {a => {b => 2}}, 'an element as the topic' }
{ my %h = a => {b => 1}; given %h { .<a><b>++ }; is-deeply %h, {a => {b => 2}}, 'a nested element' }
{ my %h = a => {b => 1}; given %h { ++.<a><b> }; is-deeply %h, {a => {b => 2}}, 'a nested element, prefix' }
{ my $x; given $x { .<a>++ }; is-deeply $x, {a => 1}, 'an undefined topic becomes a Hash' }
{ my $x; given $x { .[0]++ }; is-deeply $x, [1], 'an undefined topic becomes an Array' }
{ my %h = a => 1; is (do given %h { .<a>++ }), 1, 'the value of the postfix form' }
{ my %h = a => 1; is (do given %h { ++.<a> }), 2, 'the value of the prefix form' }
{ my %h = a => 1; .<a>++ for (%h,); is-deeply %h, {a => 2}, 'for over a list literal' }
{ my @l = {a => 1}, {a => 5}; .<a>++ for @l; is-deeply @l, [{a => 2}, {a => 6}], 'for over an Array' }
{ my ($x, $y) = 1, 2; given ($x, $y) { .[0]++ }; is $x, 2, 'the variable a list holds' }
{ my $b = BagHash.new(<a b a>); given $b { .<a>++ }; is $b<a>, 3, 'a BagHash' }
{ my %h; for <a b a> -> $k { given %h { .{$k}++ } }; is-deeply %h, {a => 2, b => 1}, 'a given in a loop' }
{
    sub step(%h) { given %h { .<n>++ } }
    my %h = n => 1;
    step(%h) for ^2;
    is-deeply %h, {n => 3}, 'a parameter';
    my class C { has %.h; method m { given %!h { .<n>++ } } }
    my $c = C.new;
    $c.m for ^2;
    is-deeply $c.h, {n => 2}, 'an attribute';
}
{ my %h; given %h { .<x><y> = 1 }; is-deeply %h, {x => {y => 1}}, 'a store to a nested element' }
{ my %h; given %h { .<x><z> += 2 }; is-deeply %h, {x => {z => 2}}, 'a compound store to a nested element' }
{ my %h; given %h { .<p>[1] = 3 }; is %h<p>[1], 3, 'a store to a nested Array element' }
{ my @a = [1, 2], [3, 4]; given @a { .[1][0] = 9 }; is-deeply @a, [[1, 2], [9, 4]], 'a store two levels deep' }
{ my @l = {a => {b => 1}}, {a => {b => 5}}; .<a><b> = 0 for @l; is-deeply @l, [{a => {b => 0}}, {a => {b => 0}}], 'for, a nested element' }

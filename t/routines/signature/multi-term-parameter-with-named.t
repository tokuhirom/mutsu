use Test;

# A `\x` parameter of a multi beside named parameters: the calls after the
# first take a shorter way to the winner, which must bind the same thing.

my proto sub m(|) {*}
my multi sub m(\x, :$n!) { x = 5; 'n' }
my multi sub m(Str \x, :$q!) { x ~= $q; 'q' }

{
    my $v; my @seen;
    for ^4 { $v = 1; @seen.push: m($v, :n), $v }
    is-deeply @seen, [|('n', 5) xx 4], 'a scalar variable is written';
}
{
    my $v; my @seen;
    for ^4 { $v = 'a'; @seen.push: m($v, :q<b>), $v }
    is-deeply @seen, [|('q', 'ab') xx 4], 'by the other candidate';
}
{
    my @a = 1, 2; my @seen;
    for ^4 { @a[0] = 1; m(@a[0], :n); @seen.push: @a[0] }
    is-deeply @seen, [5 xx 4], 'an element is written';
    for ^4 { @a = 1, 2; m(@a, :n); @seen.push: @a.elems }
    is-deeply @seen[4..*], (1 xx 4).List, 'an array is assigned to';
}
{
    my %h; my @seen;
    for ^4 { %h = a => 1; m(%h<a>, :n); @seen.push: %h<a> }
    is-deeply @seen, [5 xx 4], 'a hash value is written';
}
for ^4 { dies-ok { m(3, :n) }, "a literal is not written ($_)" }
{
    my @kinds;
    for ^3 { for 3, 'x' -> $a { @kinds.push: (try m($a, :n)) // 'dies' } }
    is-deeply @kinds, ['dies' xx 6], 'nor a read-only variable';
}
{
    my class O { has $.a is rw; method go { m($!a, :n) } }
    my $o = O.new(a => 1); my @seen;
    for ^4 { $o.a = 1; $o.go; @seen.push: $o.a }
    is-deeply @seen, [5 xx 4], 'an attribute is written';
}

# Reading aggregates, defaults, and the named arguments.
my proto sub r(|) {*}
my multi sub r(\h, $x, :&by = &[+], :$force) { h.elems ~ by($x, 2) ~ ($force // '-') }
my multi sub r(\h, $x, Int :$pos!) { h.push($x); $pos }
my multi sub r(\h, $x, **@also, Str :$s!) { h.elems ~ @also.raku ~ $s }

{
    my @a = 1, 2;
    is-deeply (r(@a, 3) for ^3), ('25-' xx 3).List, 'omitted named arguments';
    is-deeply (r(@a, 3, :by(&[*])) for ^3), ('26-' xx 3).List, 'one passed';
    is-deeply (r(@a, 3, :force) for ^3), ('25True' xx 3).List, 'another passed';
    is-deeply (r(@a, 3, :pos(7)) for ^3), (7, 7, 7), 'a candidate picked by a named argument';
    is-deeply @a, [1, 2, 3, 3, 3], 'which pushes to the array itself';
    is-deeply (r(@a, 3, 4, [5, 6], :s<z>) for ^3), ('5[4, [5, 6]]z' xx 3).List, 'with a slurpy';
    is-deeply (r(@a, 3, :s<z>) for ^3), ('5[]z' xx 3).List, 'an empty slurpy';
}
{
    my %h = a => 1;
    is-deeply (r(%h, 3) for ^3), ('15-' xx 3).List, 'a hash';
    is-deeply (r((1, 2, 3), 3) for ^3), ('35-' xx 3).List, 'a list';
    is-deeply (r($[1, 2, 3], 3) for ^3), ('35-' xx 3).List, 'an itemized array';
}
# nextsame from a winner with a term parameter
{
    my proto sub c(|) {*}
    my multi sub c(Int \x, :$n) { 'int ' ~ callsame() }
    my multi sub c(\x, :$n) { "any {x} {$n // '-'}" }
    is-deeply (c(3, :n) for ^3), ('int any 3 True' xx 3).List, 'callsame';
    is-deeply (c(3) for ^3), ('int any 3 -' xx 3).List, 'callsame without the named argument';
    my $v = 4;
    is-deeply (c($v, :n(2)) for ^3), ('int any 4 2' xx 3).List, 'callsame of a variable';
}
{
    my proto sub w(|) {*}
    my multi sub w(\x where * > 2, :$n) { "big $n" }
    my multi sub w(\x, :$n) { "small $n" }
    is-deeply (w($_, :n(1)) for 1, 3, 1, 3), ('small 1', 'big 1', 'small 1', 'big 1'), 'a where clause';
    my @a = 1, 2, 3;
    is-deeply (w(@a, :n(1)) for ^3), ('big 1' xx 3).List, 'of an array';
}

done-testing;

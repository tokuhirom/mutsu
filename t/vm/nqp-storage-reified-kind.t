use nqp;
use Test;

# A list's `$!reified` storage is what was created or bound there, whatever
# wraps it (ADR-12700): an `IterationBuffer` for an Array and a List built at
# run time, a raw `VMArray` for a comma list and an `nqp::list`. And
# `IterationBuffer` itself is a view of a storage node, with its own type,
# methods and rendering. Expected values are rakudo 2026.11's.

plan 33;

# The type of a `$!reified` slot, read without crossing an HLL boundary.
sub k(Mu \v) {
    nqp::eqaddr(nqp::what(v), IterationBuffer) ?? 'IterationBuffer'
      !! nqp::islist(v) ?? 'raw'
      !! 'other'
}

my @arr = 1, 2;
my \lst = (1, 2);
is k(nqp::getattr(@arr, List, '$!reified')), 'IterationBuffer', 'an Array';
is k(nqp::getattr(lst, List, '$!reified')), 'other', 'a comma-list literal';
is k(nqp::getattr(List.new(1, 2), List, '$!reified')), 'IterationBuffer', 'List.new';
is k(nqp::getattr(Array.new(1, 2), List, '$!reified')), 'IterationBuffer', 'Array.new';
is k(nqp::getattr((1..3).List, List, '$!reified')), 'IterationBuffer', 'a Range .List';
is k(nqp::getattr(<a b>.Array, List, '$!reified')), 'IterationBuffer', 'a word list .Array';

my $l1 := nqp::create(List);
nqp::bindattr($l1, List, '$!reified', nqp::list(1, 2));
is k(nqp::getattr($l1, List, '$!reified')), 'other', 'a List bound with an nqp::list';

my $l2 := nqp::create(List);
nqp::bindattr($l2, List, '$!reified', IterationBuffer.new);
is k(nqp::getattr($l2, List, '$!reified')), 'IterationBuffer',
    'a List bound with an IterationBuffer keeps it';
lives-ok { nqp::getattr($l2, List, '$!reified').WHICH }, 'and its storage has the type\'s methods';

my $a1 := nqp::create(Array);
nqp::bindattr($a1, List, '$!reified', nqp::list(1, 2));
is k(nqp::getattr($a1, List, '$!reified')), 'other', 'an Array bound with an nqp::list reads raw';

my $a2 := nqp::create(Array);
nqp::bindattr($a2, List, '$!reified', nqp::create(IterationBuffer));
is k(nqp::getattr($a2, List, '$!reified')), 'IterationBuffer', 'an Array bound with a buffer';

my $ib := IterationBuffer.new;
my $l4 := nqp::create(List);
nqp::bindattr($l4, List, '$!reified', $ib);
ok nqp::eqaddr($ib, nqp::getattr($l4, List, '$!reified')), 'the bound handle is the storage';
nqp::push($ib, 9);
is $l4.raku, '(9,)', 'a push through the handle shows in the List';

# IterationBuffer is a view of its own storage node.
my $b := IterationBuffer.new;
$b.push(1);
$b.push(2);
is $b.^name, 'IterationBuffer', '.^name';
is $b.^mro.map(*.^name).join(' '), 'IterationBuffer Any Mu', '.^mro';
ok $b ~~ IterationBuffer, 'smartmatches IterationBuffer';
nok $b ~~ List, 'but not List';
nok nqp::istype($b, Positional), 'nqp::istype: not Positional';
is $b.elems, 2, '.elems';
is $b.List.raku, '(1, 2)', '.List';
is $b.raku, '(1, 2).IterationBuffer', '.raku';
is $b.gist, '(1, 2).IterationBuffer', '.gist';
ok $b.Str.starts-with('IterationBuffer<'), '.Str';
ok ?$b.^can('clear'), '.^can sees the type\'s own methods';
is nqp::clone($b).^name, 'IterationBuffer', 'a clone is an IterationBuffer';

# The view of an Array's storage answers IterationBuffer's methods.
my @c = 1, 2;
my $v := nqp::getattr(@c, List, '$!reified');
is $v.AT-POS(9).^name, 'Mu', 'AT-POS past the end is Mu';
is $v.push(5), 5, 'push answers the value';
is @c.raku, '[1, 2, 5]', 'and lands in the Array';
$v.unshift(0);
is @c.raku, '[0, 1, 2, 5]', 'unshift';
$v.clear;
is @c.elems, 0, 'clear';

# JSON::Fast's parse-array shape: the buffer is installed first, declared in
# place, and pushed onto afterwards, from a routine with an `is rw` native.
sub parse(int $pos is rw) {
    my @result;
    nqp::bindattr(@result, List, '$!reified',
      my $buffer := nqp::create(IterationBuffer));
    nqp::while(1, nqp::stmts(
        nqp::push($buffer, nqp::add_i($pos, 0)),
        ($pos = nqp::add_i($pos, 1)),
        nqp::if(nqp::isge_i($pos, 2), (return @result))))
}
my int $p = 0;
is parse($p).raku, '[0, 1]', 'pushes onto a buffer declared in a storage bind reach the Array';

my @d;
nqp::bindattr(@d, List, '$!reified', my $late := nqp::create(IterationBuffer));
nqp::push($late, 'a');
is @d.raku, '["a"]', 'a handle declared in place is rebound at the top level too';

use JSON::Fast;
is from-json('[1,[2,3]]').raku, '[1, [2, 3]]', 'JSON::Fast decodes arrays';

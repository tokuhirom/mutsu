use v6;
use Test;

# https://github.com/tokuhirom/mutsu/issues/25896
# A routine that runs a `start` block has its variables to itself: the file's
# variable of the same name keeps its value, and a closure of the file that the
# block calls finds the file's variable.

plan 24;

my @n = 1, 2;
my %h = a => 1;
my $s = 1;
my @elements = 1, 2;
my $e := @elements[0];
my $one = 1;
my $b := $one;
my &reads-n = { @n.List };
my &reads-s = { $s };

sub only-starts(@n) { await start { 1 }; @n.elems }
is only-starts([3]), 1, 'a routine with a start block reads its own @n';
is-deeply @n.List, (1, 2), '... and the @n of the file is as it was';
is-deeply reads-n(), (1, 2), '... for a closure of the file too';

sub calls(@n, &c) { await start { c() } }
is-deeply calls([3], { @n.List }), (1, 2), 'a closure called in a start block reads the @n of the file';
is-deeply calls([3], sub { @n.List }), (1, 2), '... and so does an anonymous sub';
is calls([3], { @n[0] }), 1, '... and an element of it';
is-deeply calls([3], &reads-n), (1, 2), '... and a closure in a variable';
sub named { @n.List }
is-deeply calls([3], &named), (1, 2), '... and a named sub';
calls([3], { @n.push(5) });
is-deeply @n.List, (1, 2, 5), 'a push in the closure is a push to the @n of the file';

sub pushes(@n) { await start { @n.push(9) }; @n.List }
is-deeply pushes([3]), (3, 9), 'the start block writes the @n of its routine';
is-deeply @n.List, (1, 2, 5), '... not that of the file';

sub hash-calls(%h, &c) { await start { c() } }
is-deeply hash-calls({ b => 2 }, { %h.Map }), Map.new((a => 1)), 'the same for a hash';
is-deeply %h.Map, Map.new((a => 1)), '... which keeps its value';

sub assigns($s is copy) { await start { $s = 7 }; $s }
is assigns(3), 7, 'the start block assigns to the $s of its routine';
is $s, 1, '... not to that of the file';
is reads-s(), 1, '... for a closure of the file too';

sub scalar-calls($e, &c) { await start { c() }; $e }
is scalar-calls('x', { $e++ }), 'x', 'a closure that changes a bound $e leaves the parameter alone';
is $e, 2, '... and changes the variable of the file';
is-deeply @elements.List, (2, 2), '... and the element it is bound to';

sub bound-calls($b, &c) { await start { c() } }
is bound-calls('x', { $b + 1 }), 2, 'the same for a variable bound to another';

class C { method m($e, &c) { await start { c() } } }
is C.m('x', { $e }), 2, 'the same in a method';

my &block = -> @n { await start { @n.push(9) }; @n.List };
is-deeply block([3]), (3, 9), 'a pointy block has its @n to itself';
is-deeply @n.List, (1, 2, 5), '... too';

{
    my @n = 7, 8;
    calls([3], { @n.push(9) });
    is-deeply @n.List, (7, 8, 9), "a closure finds the \@n of its block";
}

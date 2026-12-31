use Test;

# `push(@a, ...)` on an array of an enclosing routine, once a thread has run:
# the sub changes the array itself, whoever compiled the call (#25786).

plan 9;

await start { 1 };

my $source = q:to/END/;
sub pushes() { my @a; sub inner() { push @a, 'x' }; inner(); inner(); @a.join(',') }
sub pushes-parameter() { my @a; sub inner($v) { push @a, $v }; inner('y'); @a.join(',') }
sub unshifts() { my @a = 1, 2; sub inner($v) { unshift @a, $v }; inner(0); @a.join(',') }
sub appends() { my @a = 1, 2; sub inner($v) { append @a, $v, 4 }; inner(3); @a.join(',') }
sub pops() { my @a = 1, 2; sub inner($v) { pop(@a) + $v }; inner(1) ~ @a.join(',') }
sub shifts() { my @a = 1, 2; sub inner($v) { shift(@a) + $v }; inner(1) ~ @a.join(',') }
sub splices() { my @a = 1, 2, 3; sub inner($v) { splice @a, $v, 1 }; inner(1); @a.join(',') }
(pushes, pushes-parameter, unshifts, appends, pops, shifts, splices).join('|')
END
my $expected = 'x,x|y|0,1,2|1,2,3,4|31|22|1,3';
is $source.EVAL, $expected, 'from source';
is EVAL($source.AST), $expected, 'from a tree';

my @kept = 1, 2;
sub computed() { @kept }
push computed(), 3;
is @kept.join(','), '1,2,3', 'push on what a call answers';
is pop(computed()), 3, 'pop on what a call answers';
is @kept.elems, 2, 'which takes the element out';
unshift computed(), 0;
is @kept.join(','), '0,1,2', 'unshift';
my Int @typed = 1, 2;
sub typed() { @typed }
dies-ok { push typed(), 'x' }, 'an element type is still checked';
is @typed.elems, 2, 'and nothing is added';
push typed(), 3;
is @typed.join(','), '1,2,3', 'an element of the type is';

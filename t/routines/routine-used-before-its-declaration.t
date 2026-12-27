use Test;

# A scope declares its routines when it is entered. What stands before the
# declaration sees the same routine as what stands after it: with its wrappers,
# its identity and its `state` variables.

plan 14;

{
    my $before = &same;
    sub same { 1 }
    ok $before === &same, 'the routine is one object';
}

{
    &wrapped.wrap(-> $y { 7 });
    is wrapped(3), 7, 'a wrapper works before the declaration';
    sub wrapped($a) { $a }
    is wrapped(3), 7, 'and after it';
}

{
    my $handle = &unwrapped.wrap({ 5 });
    sub unwrapped { 1 }
    is unwrapped(), 5, 'a wrapped routine without parameters';
    &unwrapped.unwrap($handle);
    is unwrapped(), 1, 'the handle still takes the wrapper off';
}

{
    my $first = counted();
    sub counted { ++state $n }
    is ($first, counted()), (1, 2), 'a state variable goes on counting';
}

{
    my $first = exported();
    sub exported is export { ++state $n }
    is ($first, exported()), (1, 2), 'also in an exported routine';
}

sub outer($x) {
    my $before = &inner;
    my @seen = inner();
    sub inner { ++state $n; "$n$x" }
    @seen.push: inner();
    @seen.push: $before === &inner;
    @seen
}
is outer('a'), ('1a', '2a', True), 'in a routine';
is outer('b'), ('1b', '2b', True), 'and in its next call';

my @routines;
my @counts;
for 1, 2 {
    @counts.push: looped();
    @routines.push: &looped;
    sub looped { ++state $n }
    @counts.push: looped();
}
is @counts, (1, 2, 1, 2), 'each iteration of a loop has a routine of its own';
nok @routines[0] === @routines[1], 'they are two objects';

my @wrapped;
for 1, 2 {
    &rewrapped.wrap({ 1 + callsame });
    sub rewrapped { 1 }
    @wrapped.push: rewrapped();
}
is @wrapped, (2, 2), 'a wrapper of one iteration is not on the routine of the next';

class A {
    my $before = &member;
    sub member { 1 }
    our $same = $before === &member;
}
ok $A::same, 'in a class body';

is EVAL('my $first = evaluated(); sub evaluated { ++state $n }; $first, evaluated()'), (1, 2),
    'in an EVAL';

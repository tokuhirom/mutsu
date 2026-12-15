use Test;

plan 8;

# A user trait on a routine declared in a nested block runs once, at BEGIN
# time, as rakudo applies it while compiling the declaration (#22290).

my @seen;
my %funcs;
multi trait_mod:<is>(Routine $func, Bool :$reg!) {
    @seen.push: $func.name;
    %funcs{$func.name} = $func;
}

my @before = @seen;
is-deeply @before, [<g k add>], 'nested traits ran before the mainline';

for ^3 { sub g($a) is reg { $a * 2 } }
is-deeply @seen, [<g k add>], 'a loop body does not run the trait again';
is %funcs<g>(21), 42, 'the routine the trait registered is callable';

sub outer() { sub k() is reg { 'k' }; k() }
outer() for ^2;
is-deeply @seen, [<g k add>], 'a routine body does not run the trait again';

# A trait that mixes a role in: the run-time routine carries it.
role Described { has $.description is rw }
multi trait_mod:<is>(Routine $code, Str :$described!) {
    $code does Described($described);
}
for ^2 {
    sub answer() is described('the answer') { 42 }
    is &answer.description, 'the answer', 'the run-time routine has the mixed-in role';
}

# The routine still closes over each run-time frame.
for 1..2 -> $i {
    sub add($a) is reg { $a + $i }
    is add(10), 10 + $i, 'the routine reads this iteration';
}

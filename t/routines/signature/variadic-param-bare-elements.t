use v6;
use Test;

# The elements of a `*@x` are the arguments themselves when none of them is a
# container or Iterable, however the routine is called (#23158).

plan 47;

sub kind(*@x) { @x[0].VAR.^name }
my $v = 3;
my @a = 1, 2;

# A routine called as a value.
{
    multi mu(*@x) { @x[0].VAR.^name }
    my &g = &mu;
    is g(1), 'Int', 'a multi called through a code variable';
    is g($v), 'Scalar', '... with a variable';
    is &mu(1), 'Int', 'a multi called as &mu(1)';
    my $escaped = do { multi inner(*@x) { @x[0].VAR.^name }; &inner };
    is $escaped(1), 'Int', 'a multi that left its scope';
    is $escaped($v), 'Scalar', '... with a variable';
}

# .map with a routine.
is (1, 2).map(&kind).List, <Int Int>, '.map(&f) over a List of values';
is (^2).map(&kind).List, <Int Int>, '.map(&f) over a Range';
is <a b>.map(&kind).List, <Str Str>, '.map(&f) over words';
is @a.map(&kind).List, <Scalar Scalar>, '.map(&f) over an Array';
is ((1, 2), (3, 4)).map(&kind).List, <Scalar Scalar>, '.map(&f) over Lists';
is (1, 2).map({ kind($_) }).List, <Int Int>, 'the topic of a map over values';
is @a.map({ kind($_) }).List, <Scalar Scalar>, '... over an Array';

# Method objects.
{
    class C {
        method m(*@x) { @x[0].VAR.^name }
        multi method n(*@x) { @x[0].VAR.^name }
    }
    my $m = C.^find_method('m');
    is C.$m(1), 'Int', 'C.$m(1)';
    is $m(C, 1), 'Int', '$m(C, 1)';
    is C."m"(1), 'Int', 'C."m"(1)';
    is C."m"($v), 'Scalar', 'C."m"($v)';
    is C.n(1), 'Int', 'a multi method';
    is C.new.m(C), 'C', 'a type object of a user class';
}

# What a routine returns.
{
    sub plain { 1 }
    sub reads-var { $v }
    sub hands-out is rw { $v }
    sub list { 1, 2 }
    sub declares is rw { return-rw (my $x = 2) }
    is kind(plain()), 'Int', 'the result of a sub';
    is kind(reads-var()), 'Int', 'the result of a sub that reads a variable';
    is kind(hands-out()), 'Scalar', 'the result of an `is rw` sub';
    is kind(declares()), 'Scalar', 'a variable declared in return-rw (...)';
    is kind(list()), 'Scalar', 'a list a sub returns is flattened';
    is kind({ 5 }()), 'Int', 'the result of a block';
    is kind({ my $x = 1; $x }()), 'Scalar', 'the variable a block ends with';
    is kind(abs $v), 'Int', 'the result of a core routine';
    is kind($v max 2), 'Int', 'the result of max';
    is kind($v.succ), 'Int', 'the result of .succ';
}

# Names of values.
{
    constant K = 1;
    constant R = 1.5;
    constant L = (1, 2);
    enum E <A B>;
    my \bound = 3;
    my \held = my $;
    is kind(K), 'Int', 'a constant';
    is kind(R), 'Rat', 'a Rat constant';
    is kind(L), 'Scalar', 'a List constant';
    is kind(1, L), 'Scalar', 'a value next to a List constant';
    is kind(A), 'E', 'an enum value';
    is kind(bound), 'Int', 'a sigilless name of a value';
    is kind(held), 'Scalar', 'a sigilless name of a container';
}

# Topics.
is (kind($_) for 1, 2), <Int Int>, 'the topic of a loop over values';
is (kind($_) for ^2), <Int Int>, '... over a Range';
is (kind($_) for @a), <Scalar Scalar>, '... over an Array';
is (kind($_) for (1, 2), (3, 4)), <Scalar Scalar>, '... over Lists';
is (kind($_) given 3), 'Int', 'the topic of a given over a value';
is (kind($_) given $v), 'Scalar', '... over a variable';

# Slips and list elements.
is kind(|^3), 'Int', 'a slipped Range';
is kind(|@a), 'Scalar', 'a slipped Array';
is kind((1, 2)[0]), 'Int', 'an element of a List literal';

# A write to such an element is refused; one to a container is not.
sub store(*@x) { @x[0] = 9; @x[0] }
sub result { 1 }
sub ref is rw { @a[1] }
throws-like { store(result()) }, Exception, message => /immutable/, 'a value refuses the store';
is store(ref()), 9, 'an `is rw` result takes it';
is-deeply @a, [1, 2], '... in a container of its own';

use Test;

# What a `gather` body writes to outer variables, and the dynamic variables it
# sees, each time the consumer asks for the next value.

plan 8;

class C { has $.v }

{
    my $n = 0;
    my @seen;
    my $s = gather { for ^3 { $n++; take $n } };
    for $s<> { @seen.push("$_/$n") }
    is-deeply @seen, ['1/1', '2/2', '3/3'], 'a write is seen after each pull';
}

{
    my $o = C.new(:v(1));
    my $first = $o;
    my @seen;
    my $s = gather { take 1; $o = C.new(:v(1)); take 2; $o = $first; take 3 };
    for $s<> { @seen.push($o === $first) }
    is-deeply @seen, [True, False, True], 'another object that looks the same is seen too';
}

{
    my $x = 'a';
    my @seen;
    my $s = gather { take $x; $x = 'b'; take $x; $x = 'a'; take $x };
    for $s<> { @seen.push("$_$x"); $x = 'z' if $_ eq 'b' }
    is-deeply @seen, ['aa', 'bb', 'aa'], 'a write back to the first value is seen';
}

sub level { gather { take $*L; take $*L } }
{
    my $*L = C.new(:v(1));
    my $i = level().iterator;
    my $one = $i.pull-one.v;
    { my $*L = C.new(:v(2)); is $i.pull-one.v, 2, 'the puller of the moment lends its dynamic variable' }
    is $one, 1, 'the first pull had its own';
    is $*L.v, 1, 'and keeps it';
}

sub writes { gather { $*W = 5; take 1; $*W = 6; take 2 } }
{
    my $*W = 1;
    my @seen;
    for writes() { @seen.push($*W) }
    is-deeply @seen, [5, 6], 'the body writes the dynamic variable of its puller';
}

sub nodes($n) { gather { take $n.key; for $n.value { .take for nodes($_) } } }
my $tree = a => [b => [c => []], d => [e => [], f => []]];
is nodes($tree).join, 'abcdef', 'a tree walked by nested gathers';

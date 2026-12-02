use Test;

# A `.map` block whose last statement names a variable the block declares
# hands back that variable's container, as the block does when called
# directly (#17094). Each call declares a fresh variable, so the Seq's
# elements are distinct containers holding their own values. An outer
# variable's container is not collected by the inline map loop, which
# evaluates several elements before they are stored, so a running sum keeps
# each step's value. Every expected value was checked against rakudo.

plan 11;

is ('a',).map(-> $k { my $x = 3; $x })[0].VAR.^name, 'Scalar',
    'a block-local variable tail is a container';
is ('a',).map({ my $x = 3; $x })[0].VAR.^name, 'Scalar',
    '... in a bare block too';
is-deeply (1, 2, 3).map({ my $x = $_ * 10; $x }).List, (10, 20, 30),
    'each element holds its own value';
{
    my $s = (1, 2).map({ my $x = $_; $x }).List;
    nok $s[0] =:= $s[1], 'the containers are distinct';
}
{
    my @t = (^3).map({ my $y = $_; $y });
    @t[0] = 99;
    is-deeply @t, [99, 1, 2], 'assigning one element leaves the others';
}
{
    my $acc = 0;
    my @sums = (1, 2, 3).map({ $acc += $_; $acc });
    is-deeply @sums, [1, 3, 6], 'a running sum over an outer variable keeps each step';
}
is ('a',).map(-> $k { 7 })[0].VAR.^name, 'Int', 'a literal tail stays a value';
{
    my %h = a => 1;
    is ('a',).map(-> $k { %h{$k} })[0].VAR.^name, 'Scalar', 'a subscript tail is still a container';
}
is-deeply (1, 2).grep({ my $x = $_; $x > 1 }).List, (2,), 'grep with a local tail is unaffected';
is-deeply (^2).map({ my @a = $_, $_; @a }).List, ([0, 0], [1, 1]), 'an array tail is unaffected';

sub counter(@xs) { @xs.map({ state $n = 0; $n++; $n }) }
is counter([1, 2, 3]).join(','), '1,2,3', 'a state variable tail keeps each step';

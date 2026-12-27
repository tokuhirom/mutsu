use Test;

# A sub in the body of a class or role reads the variables around the type's
# declaration, whoever calls it (#24964).

plan 19;

{
    my $x = 5;
    class InBlock { sub get { $x }; method m { get } }
}
is InBlock.m, 5, 'a class declared in a block that has ended';
{
    my $x = 6;
    is InBlock.m, 5, 'the caller has a variable of that name';
}

sub make($x) { my class Local { sub get { $x }; method m { get } }; Local }
is make(3).m, 3, 'a class declared in a sub';

{
    my $x = 5;
    role RoleInBlock { sub get { $x }; method m { get } }
}
class DoesRole does RoleInBlock { }
is DoesRole.m, 5, 'a role declared in a block that has ended';
{
    my $x = 6;
    is DoesRole.m, 5, 'the caller of the composed method has a variable of that name';
    is (1 but RoleInBlock).m, 5, 'a mixin';
    is RoleInBlock.new.m, 5, 'a pun';
    class LateRole does RoleInBlock { }
    is LateRole.m, 5, 'a class that composes it in the scope of the other variable';
}

sub mixed($x) { my role R[$y] { sub get { $x + $y }; method m { get } }; 5 but R[2] }
is mixed(3).m, 5, 'a role with a parameter';

{
    my $x = 5;
    role OwnVariable { my $x = 7; sub get { $x }; method m { get } }
}
class DoesOwn does OwnVariable { }
is DoesOwn.m, 7, 'a variable of the body is nearer';

my $count = 1;
role Counts { sub next { $count++ }; method m { next } }
class DoesCounts does Counts { }
{
    my $count = 30;
    DoesCounts.m;
    is $count, 30, 'the variable of the caller is left alone';
}
is $count, 2, 'and the one around the role is written';

my @list = 1, 2;
role Pushes { sub add { @list.push(5) }; method m { add } }
class DoesPushes does Pushes { }
{
    my @list = 3;
    DoesPushes.m;
    is-deeply @list, [3], 'the same for an array';
}
is-deeply @list, [1, 2, 5], 'which is changed around the role';

{
    my $x = 5;
    my $y = 6;
    role Nested {
        sub get { sub inner { sub deep { $x }; deep() }; inner() }
        sub sum($x) { sub inner { $x + $y }; inner() }
        method m { get() }
        method n { sum(7), sum(8) }
    }
}
class DoesNested does Nested { }
{
    my $x = 60;
    my $y = 70;
    is DoesNested.m, 5, 'a sub in a sub of the body';
    is-deeply DoesNested.n, (13, 14), 'beside a parameter of the sub around it';
}

{
    my $x = 5;
    class Multi { proto get(|) {*}; multi get(Int) { $x }; multi get(Str) { $x + 1 }; method m { get(1), get('a') } }
}
{
    my $x = 60;
    is-deeply Multi.m, (5, 6), 'the candidates of a multi';
}

my $tag = 'program';
my ($left, $right) = 1, 2;
class OwnOur {
    our $tag = 'class';
    our ($left, $right) = 3, 4;
    our sub tag { $tag }
    our sub sum { $left + $right }
}
is OwnOur::tag(), 'class', 'an our variable of the body is nearer';
is OwnOur::sum(), 7, 'declared in a list too';

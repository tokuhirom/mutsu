use Test;

# Every variable that a class body declares is the body's own, wherever in a
# statement its `my` stands: under a modifier or inside an expression.

plan 47;

class Given { my $x = $_ given 5; method m { $x } }
is Given.m, 5, 'a declaration under given';

class For { my $x = $_ for 5, 6; method m { $x } }
is For.m, 6, 'a declaration under for';

class While { my $x = 1 while $++ < 1; method m { $x } }
is While.m, 1, 'a declaration under while';

class Array { my @x = $_, 7 given 5; method m { @x } }
is-deeply Given::.keys.elems, 0, 'a my variable is not in the stash';
is-deeply Array.m, [5, 7], 'an array under given';

class Sub { my $x = $_ given 5; sub m { $x }; method n { m() } }
is Sub.n, 5, 'a sub of the body reads it';

class Changed { has $.y = 1; my $x = $_ given 5; $x++; method m { $x } }
is Changed.m, 6, 'a later statement changes it';

class Package { our $x = $_ given 5; method m { $x } }
is Package.m, 5, 'an our variable under given';
is $Package::x, 5, 'and by its full name';

class Term { my \x = $_ given 5; method m { x } }
is Term.m, 5, 'a sigilless variable under given';

role R { my $x = $_ given 5; method m { $x } }
is R.new.m, 5, 'a role body';

class Parens { (my $x = 5); method m { $x } }
is Parens.m, 5, 'a declaration in parentheses';

class Modified { (my $x = $_) given 5; method m { $x } }
is Modified.m, 5, 'a declaration in parentheses under given';

class Argument { my @seen; @seen.push(my $x = 5); method m { $x, @seen } }
is-deeply Argument.m, (5, [5]), 'a declaration in an argument';

class Inner { my \v = my $x = 1; { my \v = 2 }; method m { $x, v } }
is-deeply Inner.m, (1, 1), 'a declaration in the initializer of a sigilless one';

class Chain { my $v = my $x = 1; { my $x = 2 }; $v++; method m { $x, $v } }
is-deeply Chain.m, (1, 2), 'a declaration in the initializer of a variable';

# The same declarations outside a class.

my \term = $_ given 5;
is term, 5, 'a sigilless variable under given in the unit';

my Int $typed = $_ for ();
is-deeply $typed, Int, 'a declaration whose loop never runs still declares';

my $limited where * > 3 = $_ given 5;
is $limited, 5, 'a declaration with a where clause under given';

my @blocks;
my $shared = $_ for 1, 2;
@blocks.push: { $shared++ };
@blocks[0]();
is $shared, 3, 'the loop assigns the one variable';

class Alias { my $x = 1; my $v := $x; { my $v = 2 }; method m { $x, $v } }
is-deeply Alias.m, (1, 1), 'a block that hides a bound variable leaves what it is bound to';

{
    my $x = 1;
    my $v := $x;
    { my $v = 2 }
    { my $other = 1 }
    is EVAL('$x'), 1, 'and so in a block';
}

class Group { my ($a, $b) = $_, 3 given 5; method m { $a, $b } }
is-deeply Group.m, (5, 3), 'a list of variables under given';

class Condition { if (my $x = 5) { }; method m { $x } }
is Condition.m, 5, 'a declaration in the condition of an if';

class Operand { my @seen; @seen.push(1) if (my $x = 5); method m { $x, @seen } }
is-deeply Operand.m, (5, [1]), 'a declaration in the condition of a modifier';

class If { if my $x = 5 { }; method m { $x } }
is If.m, 5, 'a declaration in the condition of an if, without parentheses';

class Elsif { if 0 { } elsif my $x = 5 { }; method m { $x } }
is Elsif.m, 5, 'in the condition of an elsif';

class Loop { loop (my $x = 0; $x < 3; $x++) { }; method m { $x } }
is Loop.m, 3, 'in the start of a loop';

class With { with my $x = 5 { }; method m { $x } }
is With.m, 5, 'in the topic of a with';

class List { for my @x = 1, 2 { }; method m { @x } }
is-deeply List.m, [1, 2], 'in the list of a for';

class Try { try my $x = 5; method m { $x } }
is Try.m, 5, 'under try';

class Typed { (my Int $x = 5); method m { $x = 'a' } }
throws-like { Typed.m }, X::TypeCheck::Assignment, 'a typed one keeps its type';

class Bound { (my $x := 5); (my \y = 6); method m { $x, y } }
is-deeply Bound.m, (5, 6), 'one that is bound, and a sigilless one';

class Our { (our $x = 5); method m { $x } }
is-deeply (Our.m, $Our::x), (5, 5), 'an our variable in parentheses';

class Sum { my $x += 5 while $++ < 3; method m { $x } }
is Sum.m, 15, 'a compound assignment under while';

class New { my Hash $x .= new given 1; method m { $x } }
is-deeply New.m, Hash.new, 'a .= declaration under given';

class Signature { my (Int $a, Str $b) = $_, 'b' given 1; my (\c, \d) = 3, 4 given 1; method m { $a, $b, c, d } }
is-deeply Signature.m, (1, 'b', 3, 4), 'typed and sigilless lists under given';

class Inner-Block { { my $x = 5 }; try { my $y = 6 }; method m { EVAL '$x' } }
throws-like { Inner-Block.m }, X::Undeclared, 'a variable of a nested block is not the body\'s';

# The value of a group is the list of its variables.
{
    my $given;
    class Handed {
        $given = (my ($x, @y)).elems;
        method both { $x = 3; @y.push(4); $x + @y[0] }
    }
    is $given, 2, 'a group of variables in an expression';
    is Handed.both, 7, 'and the methods read them';
}
{
    class BoundToGroup {
        my (\a, \b) := my ($x, $y);
        method set { $x = 1; $y = 2; a + b }
    }
    is BoundToGroup.set, 3, 'names bound to a group of variables';
}

# The names of a signature are the body's own, too.
{
    my $inside;
    class Unpacked {
        my (\a, $b, @c) := (3, 4, [5]);
        $inside = a;
        method sum { a + $b + @c[0] }
        method assign { a = 9 }
    }
    is $inside, 3, 'a sigilless name of a signature in a later statement';
    is Unpacked.sum, 12, 'and in a method';
    dies-ok { Unpacked.assign }, 'a value cannot be assigned to';
}
{
    class ToElement {
        my @list = 1, 2;
        my \first := @list[0];
        method set { first = 5; @list }
    }
    is-deeply ToElement.set, [5, 2], 'a name bound to an element writes it';
}
{
    role OfType[\T] {
        my (\a, \b) := (T, 4);
        method total { a + b }
    }
    is (OfType[5].total, OfType[6].total), (9, 10), 'in a role with an argument';
}

# Binding a variable of the body leaves another body's variable writable.
{
    class Binds { (my $n := 5); method n { $n } }
    class Assigns { (our $n = 5); method n { $n } }
    { class Nested { my $n; } }
    is (Binds.n, Assigns.n, $Assigns::n), (5, 5, 5), 'a variable bound in parentheses';
}

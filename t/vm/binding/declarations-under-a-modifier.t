use Test;

# Declarations under a statement modifier, and what their scope holds before
# they run (#25198). Every row was compared with Rakudo.

plan 43;

# A bind keeps what the last pass bound.
{
    my $x := $_ for 5, 6;
    is $x, 6, 'my $x := $_ for LIST';
    my @x := $_ for [1, 2],;
    is-deeply @x, [1, 2], 'my @x := $_ for LIST';
    my %h := $_ given {a => 1};
    is-deeply %h, {a => 1}, 'my %h := $_ given';
    my $y := $_ if $_ > 1 for 1, 2, 3;
    is $y, 3, 'my $y := $_ if COND for LIST';
    my &f := { 5 } if 1;
    is f(), 5, 'my &f := { } if COND';
    our $o := $_ for 7;
    is $o, 7, 'our $o := $_ for LIST';
    my $source = 5;
    my $alias := $_ for $source;
    $alias = 7;
    is $source, 7, 'the bound variable is an alias of the element';
}
sub bound-in-routine { my $x := $_ for 5; $x }
is bound-in-routine(), 5, 'the bind of a routine is seen by what follows';
throws-like { my $x := $_ for 5; $x = 7 }, Exception, 'a bound value stays immutable';
throws-like { my Int $x := $_ for 'a' }, X::TypeCheck::Binding, 'the type is checked';

# In parentheses each pass answers the one variable.
{
    is-deeply (my $x = $_ for 5, 6).List, (6, 6), '(my $x = $_ for LIST)';
    is $x, 6, '... declares $x in the scope around it';
    is-deeply (my @x = $_ for 5, 6).List, ([6], [6]), '(my @x = $_ for LIST)';
    is-deeply (state $s += $_ for 5, 6).List, (11, 11), '(state $s += $_ for LIST)';
    is ([+] (my $y = $_ for 5, 6)), 12, 'a reduction reads the variable';
    is (my $z for 5, 6).elems, 2, '(my $z for LIST)';
}

# A bare type capture takes no value of an assigned list.
{
    my (::T, $x, $y) = 1, 2, 3;
    is-deeply ($x, $y), (1, 2), 'my (::T, $x, $y) = LIST';
}
{
    my ($a, (::T, $x), $y) = 1, (2, 3), 4;
    is-deeply ($a, $x, $y), (1, 2, 4), 'a capture in a nested group';
}
{
    my (::T, @a) = 1, 2, 3;
    is-deeply @a, [1, 2, 3], 'an array after a capture';
}
{
    my (::T $t, $x) = 1, 2;
    is-deeply ($t, $x), (1, 2), 'a capture with a variable takes one';
}
{
    my (::T, $x) := (Int, 1);
    is $x, 1, 'a bind gives the capture its argument';
}

# The pad holds a variable from the start of its scope.
{
    is-deeply MY::.keys.grep(/later/).sort.List, ('$later', '%later', '@later'),
        'MY:: lists the variables declared further down';
    nok MY::<$later>.defined, '... which have no value yet';
    ok MY::<$later> === Int, '... but the default of their type';
    is-deeply MY::<@later>, [], '... or are empty';
    my Int $later = 1;
    my @later = 1;
    my %later = a => 1;
    is MY::<$later>, 1, 'MY:: reads the value once it is stored';
}
{
    is-deeply MY::.keys.grep(/inner/).List, (), 'not those of a nested block';
    { my $inner = 1 }
}
# `undefine $_` writes to what `$_` stands for.
{
    my @a = 1, 2;
    undefine $_ for @a;
    is-deeply @a, [Any, Any], 'undefine $_ for @a';
    my Int @i = 1, 2;
    undefine $_ for @i;
    ok @i.all === Int, 'a typed element gets its type back';
    my %h = a => 1;
    undefine $_ for %h.values;
    is-deeply %h, {a => Any}, 'undefine $_ for %h.values';
    my @m = 1, 2;
    @m.map({ undefine $_ }).eager;
    is-deeply @m, [Any, Any], 'undefine $_ in a map';
    my @b = 1, 2;
    undefine $_ given @b;
    is-deeply @b, [], 'undefine $_ given @b';
    $_ = 5;
    undefine $_;
    ok $_ === Any, 'undefine $_';
}
dies-ok { undefine $_ for 1 }, 'a literal is refused';
dies-ok { undefine $_ given 'a' }, '... under given too';

# `undefine` of a variable.
{
    my $x = [1, 2];
    undefine $x;
    ok $x === Empty, 'a scalar holding an array gets Empty';
    my Int $i = 5;
    undefine $i;
    ok $i === Int, 'a typed scalar gets its type';
    my $d is default(3) = 5;
    undefine $d;
    is $d, 3, 'is default';
}
sub undefines-readonly($x) { undefine $x }
dies-ok { undefines-readonly(1) }, 'a readonly parameter is refused';
sub undefines-rw($x is rw) { undefine $x }
{
    my $x = 1;
    undefines-rw($x);
    ok $x === Any, 'an rw parameter reaches the variable';
}

# `Nil` stored through a sigilless parameter bound to `$_`.
sub reset(\x) { x = Nil }
{
    $_ = 5;
    reset($_);
    ok $_ === Any, 'Nil through a parameter resets $_';
    my @a = 1, 2;
    @a.map({ reset($_) }).eager;
    is-deeply @a, [Any, Any], '... and the elements of a map';
    my Mu $m = 1;
    reset($m);
    ok $m === Mu, 'a Mu variable gets Mu back';
}

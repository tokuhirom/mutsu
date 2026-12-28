use Test;

# What a statement leaves behind for the ones after it: the read-only mark
# of a binding, and the names of an ended block (#25131).

plan 22;

class Bound {
    my $x;
    $x := 5;
    method set       { $x = 3 }
    method increment { $x++ }
    method get       { $x }
}
my $x = 3;
dies-ok { Bound.set }, 'a class variable bound to a value is read-only';
dies-ok { Bound.increment }, 'for ++ too';
is Bound.get, 5, 'and keeps its value';
is $x, 3, 'the variable of the same name outside is another one';

class Again {
    my $y := 5;
    $y := my $ = 6;
    method set { $y = 7; $y }
}
is Again.set, 7, 'binding it to a container makes it writable';

{
    my $z := $_ given 5;
    dies-ok { $z = 3 }, 'a variable bound to a value by a statement with given';
    is $z, 5, 'keeps that value';
}
{
    my $a = 1;
    my $z := $_ given $a;
    $z = 3;
    is $a, 3, 'one bound to a variable writes to it';
}

{ my &foo = { 1 } }
enum Letters <foo bar>;
is foo.key, 'foo', 'an enum value named like a routine of an ended block';
is foo.value, 0, 'is that value';
{
    my &later = { 8 };
    my $c = { later };
    is $c(), 8, 'a routine of an enclosing block is called';
}

# A named routine in a block writes the block's own `is copy` parameter.
{
    my @seen;
    for 5, 6 -> $x is copy { sub up { $x++ }; up; up; @seen.push: $x }
    is @seen, [7, 8], 'the parameter of a for loop';
    @seen = ();
    for 1 .. 2 -> Int $x is copy { up; @seen.push: $x; sub up { $x++ } }
    is @seen, [2, 3], 'a typed one of a range, the routine below its call';
    @seen = ();
    for 5, 6 -> $x is copy { sub up { sub in { $x++ }; in }; up; @seen.push: $x }
    is @seen, [6, 7], 'a routine in a routine';
    @seen = ();
    for 5, 6 -> $x is copy { if True { sub up { $x++ }; up }; @seen.push: $x }
    is @seen, [6, 7], 'a routine in a nested block';
    @seen = ();
    (5, 6).map(-> $x is copy { sub up { $x++ }; up; @seen.push: $x }).eager;
    is @seen, [6, 7], 'the parameter of a block given to map';
    @seen = ();
    if 5 -> $x is copy { sub up { $x = 3 }; up; @seen.push: $x }
    is @seen, [3], 'the parameter of an if';
}
{
    my &t = -> $x is copy { sub up { $x += 2 }; up; $x };
    is (t(5), t(6)), (7, 8), 'the parameter of a stored block';
    my @subs;
    for 1, 2 -> $x is copy { sub up { $x++ }; up; @subs.push: { $x++ } }
    is (@subs[0](), @subs[0](), @subs[1]()), (2, 3, 3), 'each run has its own';
}

{
    sub clears($x) { undefine $x }
    dies-ok { clears(1) }, 'undefine of a read-only parameter is refused';
    sub clears-own(Int $x is copy) { undefine $x; $x }
    is clears-own(1).raku, 'Int', 'undefine leaves the type object of the variable';
}

{
    throws-like '{ my &gone = sub { 3 } }; { say gone }', X::Undeclared::Symbols,
        'the word of the code variable of an ended block is undeclared';
}

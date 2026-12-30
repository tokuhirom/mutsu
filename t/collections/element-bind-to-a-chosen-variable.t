use Test;

plan 24;

# `%h<k> := COND` binds the container of the operand the conditional answers.
{
    my $y = 3;
    my %h;
    %h<k> := Any // $y;
    $y = 4;
    is %h<k>, 4, '// answers its right operand';
    %h<k> = 5;
    is $y, 5, 'a store to the element reaches the variable';
}
{
    my $y = 3;
    my @a = 1, 2;
    @a[0] := $y || 5;
    @a[0] = 7;
    is $y, 7, '|| answers its left operand';
}
{
    my $y = 0;
    my %h;
    %h<k> := $y && 5;
    %h<k> = 7;
    is $y, 7, '&& answers its left operand';
}
{
    my $y = 3;
    my %h;
    %h<k> := (0 or $y);
    %h<l> := (1 and $y);
    %h<m> := 0 ^^ $y;
    $y = 4;
    is-deeply %h, { k => 4, l => 4, m => 4 }, 'or, and, ^^';
}
{
    my $y = 3;
    my $z = 4;
    my %h;
    %h<k> := (0 ?? $z !! $y);
    %h<k> = 8;
    is-deeply ($y, $z), (8, 4), 'a parenthesized ?? !!';
}
{
    my $y = 3;
    my %h;
    %h<k> := (0 || (Any // $y));
    %h<l> := (1 ?? (Any // $y) !! 3);
    %h<a><b> := Any // $y;
    $y = 7;
    is-deeply %h, { k => 7, l => 7, a => { b => 7 } }, 'nested conditionals and elements';
}
{
    my %h;
    %h<k> := (Any // my $z = 5);
    %h<k> = 7;
    is $z, 7, 'a variable declared in the operand';
}
{
    my %h = a => 1;
    %h<k> := %h<b> // %h<a>;
    %h<k> = 7;
    is %h<a>, 7, 'an element as the operand';
}
{
    my %h;
    %h<k> := 0 || 5;
    dies-ok { %h<k> = 6 }, 'a value stays a value';
    is %h<k>, 5, '... and is kept';
}
{
    my $y = 3;
    my $x := 0 ^^ $y;
    $x = 8;
    is $y, 8, 'a variable bound to ^^';
}

# A `:=` checks the type of a variable that was declared by a bind, wherever
# the `:=` is.
{
    my Int $n := 3;
    my &c = { $n := "x" };
    throws-like { c() }, X::TypeCheck::Binding, 'a rebind in a block';
    is $n, 3, '... leaves the variable';
    my &d = { my $s = 7; $n := $s };
    d();
    is $n, 7, 'a value of the type is bound';
}
{
    my Int $n := 3;
    my &c = -> { -> { $n := "x" } };
    throws-like { c()() }, X::TypeCheck::Binding, 'a rebind two blocks deep';
    my &d = { my $n = 1; $n := "x"; $n };
    is d(), 'x', 'a variable of the block has no such type';
    my &e = -> $n is copy { $n := "x"; $n };
    is e(1), 'x', 'nor has a parameter';
}
{
    my Str $n := "z";
    { my Int $n := 3; }
    my &d = { $n := "q" };
    d();
    is $n, 'q', 'the type of an inner variable is not that of the outer one';
}
{
    sub f { state Int $n := 3; $n := "x" }
    throws-like { f() }, X::TypeCheck::Binding, 'a state variable';
    sub g { state Int $n := 3; my &c = { $n := "x" }; c() }
    throws-like { g() }, X::TypeCheck::Binding, 'a state variable, in a block';
}
{
    sub f(Int $n is rw) { my &c = { $n := "x" }; c() }
    my $q = 3;
    throws-like { f($q) }, X::TypeCheck::Binding, 'a parameter';
    is $q, 3, '... leaves the argument';
}
{
    my Int:D $n := 3;
    my &c = { $n := Int };
    throws-like { c() }, X::TypeCheck::Binding, 'a type object for Int:D';
}

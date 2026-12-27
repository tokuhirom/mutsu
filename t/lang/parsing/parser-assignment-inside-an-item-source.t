use Test;

# In the initializer of a scalar, the value of `name => ...` and the source of
# `$x += ...` a comma ends the expression, so an assignment there takes one item
# whatever it assigns to. Everywhere else it takes the list.

plan 37;

class A { has $.x is rw = 1 }

{
    my @b;
    my $z = @b = 5;
    is-deeply $z, [5], 'an initializer of one item';
    EVAL 'my @c; my $y = @c = 5, 6; is-deeply @c, [5], "an array in an initializer"';
    EVAL 'my %h; my $y = %h<k> = 5, 6; is-deeply %h, {k => 5}, "an element"';
    EVAL 'my $a = A.new; my $y = $a.x = 7, 8; is $a.x, 7, "an accessor"; is $y, 7, "and the variable"';
    EVAL 'sub g is rw { state $ = 1 }; my $y = g() = 7, 8; is g(), 7, "a call"';
    EVAL 'my @c; my $y = @c := (5, 6), 7; is-deeply $y, (5, 6), "a binding"';
    EVAL 'my $x = 1; my $y = do { $x } = 5, 6; is $x, 5, "what a block answers"';
    EVAL 'my @c; class B { has $.z = @c = 5, 6 }; B.new; is-deeply @c, [5], "the default of an attribute"';
    $z = (@b = 5, 6);
    is-deeply @b, [5, 6], 'parentheses hold the list';
    my $w = [@b = 7, 8];
    is-deeply @b, [7, 8], 'and brackets';
    my $v = @b[@b = 0, 1];
    is-deeply @b, [0, 1], 'and a subscript';
    my $u = do { @b = 1, 2 };
    is-deeply @b, [1, 2], 'and a block';
    $z = @b = 3, 4;
    is-deeply @b, [3, 4], 'a statement assigns the list';
}

{
    my %g;
    my %h = a => %g<k> = 7, b => 2;
    is-deeply %h, {a => 7, b => 2}, 'the value of a pair: an element';
    is-deeply %g, {k => 7}, 'which takes that item';
    my $a = A.new;
    %h = a => $a.x = 7, b => 8;
    is-deeply %h, {a => 7, b => 8}, 'an accessor';
    my $x = 1;
    %h = a => do { $x } = 7, b => 2;
    is-deeply %h, {a => 7, b => 2}, 'what a block answers';
    is $x, 7, 'and its variable';
    my @b;
    %h = a => @b := (5, 6), c => 3;
    is-deeply %h, {a => (5, 6), c => 3}, 'a binding';
}

{
    my @b;
    my %h;
    EVAL 'my $z = 1; $z += @b = 5, 6; is $z, 2, "behind += of a scalar"; is-deeply @b, [5], "an array takes one item"';
    EVAL 'my $z = 1; $z //= @b = 7, 6; is-deeply @b, [5], "//= does not run it"';
    my $z = 1;
    $z += %h<k> = 5, 6;
    is $z, 3, 'an element takes the list';
    is-deeply %h, {k => $(5, 6)}, 'which it holds';
    %h = ();
    %h<k> += @b = 5, 6;
    is-deeply %h, {k => 2}, 'and so does anything behind += of an element';
    is-deeply @b, [5, 6], 'which it holds';
    my $a = A.new;
    $a.x += @b = 7, 8;
    is $a.x, 3, 'or of an accessor';
    is-deeply @b, [7, 8], 'which it holds';
    EVAL '$a.x = 1; $a.x ~= 7, 6; is $a.x, "17", "an accessor takes one item"';
}

{
    my $x = 1;
    my @a = 0, do { $x } = 5, 6;
    is-deeply $x, $(5, 6), 'what a block answers takes the list as an item of a list';
    sub f(*@) { }
    f 0, do { $x } = 7, 8;
    is-deeply $x, $(7, 8), 'as an argument';
    f(do { $x } = 1, 2);
    is-deeply $x, $(1, 2), 'in parentheses';
    do { $x } = 3, 4;
    is-deeply $x, $(3, 4), 'as a statement';
    my $z;
    $z = do { $x } = 5, 6;
    is-deeply $z, $(5, 6), 'under another assignment';
}

for 'my $x = BEGIN { 1 } = 3', 'my $x = supply { 1 } = 3' -> $source {
    throws-like $source, Exception, $source, message => /'Cannot modify an immutable'/;
}

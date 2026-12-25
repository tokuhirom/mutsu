use v6;
use Test;

# The block of a control statement gets the value the statement tested, and a
# placeholder in it is a parameter like a written one (#24057).

plan 53;

# `else` and `unless` get the tested value, not its negation.
{
    my @got;
    if 0 { } else { @got.push: $^a }
    unless 0 { @got.push: $^a }
    unless "" { @got.push: $^a }
    if 0 { } elsif "" { } else { @got.push: $^a }
    is-deeply @got, [0, 0, "", ""], 'else / unless { $^a } get the tested value';
}
{
    my $v = 0;
    my $r;
    if $v { } else { $r = @_.raku }
    is $r, '[0]', 'else { @_ }';
    unless $v { $r = @_.raku }
    is $r, '[0]', 'unless { @_ }';
    unless () { $r = @_.raku }
    is $r, '[]', 'an empty list gives an empty @_';
}
is (if 0 { 1 } else { $^a + 1 }), 1, 'else { $^a } in an expression';
is (do unless 0 { $^a }), 0, 'do unless { $^a }';
is-deeply (do unless 1 { $^a }), Empty, 'do unless that does not run is Empty';
is-deeply (do unless 1 -> $x { $x }), Empty, 'so it is with a signature';
{
    sub f($n) { if $n { 1 } elsif $n eq 'x' { 2 } else { $^z } }
    is-deeply f(0), False, 'an else after an elsif gets the last tested value';
    sub g($n) { unless $n { $^z } }
    is-deeply g(0), 0, 'unless as the value of a routine';
}
{
    constant OFF = 0;
    my $r;
    unless OFF { $r = $^a }
    is-deeply $r, 0, 'a constant condition';
}

# A block under a modifier is the block of the same statement.
{
    my $r;
    { $r = @_.raku } given 5;
    is $r, '[5]', '{ @_ } given';
    { $r = @_.raku } if 5;
    is $r, '[5]', '{ @_ } if';
    { $r = @_.raku } unless 0;
    is $r, '[0]', '{ @_ } unless';
    { $r = @_.raku } with (1, 2);
    is $r, '[1, 2]', '{ @_ } with';
    { $r = @_.raku } without Int;
    is $r, '[Int]', '{ @_ } without';
    my $i = 0;
    { $r = @_.raku } while $i++ < 1;
    is $r, '[]', '{ @_ } while gets nothing';
    $i = 0;
    throws-like { { $r = $^a } while $i++ < 1 }, Exception,
        message => /'expected 1 argument but got 0'/, '{ $^a } while gets nothing';
}
{
    sub f { my $in; { $in = @_.raku } given 5; ($in, @_.raku) }
    is-deeply f(1), ('[5]', '[1]'), 'the @_ of the routine is another one';
    sub g { my $all = @_.raku; my $in; { $in = @_.raku } given 5; ($all, $in) }
    is-deeply g(1), ('[1]', '[1]'), 'unless the routine read its own before';
    sub h { my $in; $in = @_.raku if 5; $in }
    is h(1), '[1]', 'a modified statement has no block of its own';
}

# What a scalar or an element holds is one argument.
{
    my $v = [1];
    my @a = [1], [2];
    my $r;
    given $v { $r = @_.raku }
    is $r, '[[1],]', 'given $v';
    if $v { $r = @_.raku }
    is $r, '[[1],]', 'if $v';
    with $v { $r = @_.raku }
    is $r, '[[1],]', 'with $v';
    { $r = @_.raku } given $v;
    is $r, '[[1],]', '{ } given $v';
    given @a[0] { $r = @_.raku }
    is $r, '[[1],]', 'given @a[0]';
    my $e = [];
    unless $e { $r = @_.raku }
    is $r, '[[],]', 'unless $e';
    given [1, 2] { $r = @_.raku }
    is $r, '[1, 2]', 'an array that no scalar holds is flattened';
    with (1, 2) { $r = @_.raku }
    is $r, '[1, 2]', 'so is a list';
}

# A block that takes its value as a parameter leaves `$_` alone.
{
    $_ = 9;
    my $r;
    given 5 { $r = "$^a $_" }
    is $r, '5 9', 'given { $^a }';
    with 5 { $r = "$^a $_" }
    is $r, '5 9', 'with { $^a }';
    with Int { } else { $r = $^a.raku ~ " $_" }
    is $r, 'Int 9', 'with else { $^a }';
    with Int { } orwith 5 { $r = "$^a $_" }
    is $r, '5 9', 'orwith { $^a }';
    { $r = "$^a $_" } given 5;
    is $r, '5 9', '{ $^a } given';
    { $r = "$^a $_" } with 5;
    is $r, '5 9', '{ $^a } with';
    given 5 { $r = "@_[] $_" }
    is $r, '5 9', 'given { @_ }';
    { $r = "@_[] $_" } with 5;
    is $r, '5 9', '{ @_ } with';
    is (do given 5 { $^a + $_ }), 14, 'do given { $^a }';
    given 5 { $r = $^a; when 9 { $r = "when $r" } }
    is $r, 'when 5', 'a `when` in it tests the enclosing topic';
    given 5 -> $a, $b? { $r = "$a $_" }
    is $r, '5 9', 'several parameters';
    with 5 -> $a, $b? { $r = "$a $_" }
    is $r, '5 9', 'several parameters of a with';
    given 5 -> *@all { $r = "@all[] $_" }
    is $r, '5 9', 'a slurpy parameter';
}

# The parameter is read-only.
{
    my $v = 5;
    for 'if $v { $^a = 7 }', 'given $v { $^a = 7 }', 'with $v { $^a = 7 }',
        '{ $^a = 7 } given $v', 'my $i = 0; while $i++ < 1 { $^a = 7 }' -> $code {
        try EVAL $code;
        ok $!.defined && $!.message.contains('readonly'), "refused: $code";
    }
    is $v, 5, 'and the variable keeps its value';
    if 5 { my $c = $^a; $c++; is $c, 6, 'a copy is writable' }
}

# The number of arguments, and the type of an array parameter.
throws-like 'if 0 { } else { "$^a $^b" }', Exception,
    message => /'expected 2 arguments but got 1'/, 'else { $^a $^b }';
throws-like '{ "$^a $^b" } given 5', Exception,
    message => /'expected 2 arguments but got 1'/, '{ $^a $^b } given';
throws-like 'unless 0 { @^a }', X::TypeCheck::Binding, 'unless { @^a }';

# `repeat` has no condition value on its first pass.
{
    my $i = 0;
    my @got;
    repeat { @got.push: @_.raku } while $i++ < 1;
    is-deeply @got, ['[Any]', '[Bool::True]'], 'repeat { @_ }';
}

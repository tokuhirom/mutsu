use Test;

# A subscript store whose target is an expression, not a variable, reaches the
# container the expression names, or is refused (#23496).

plan 44;

# A buffer behind an accessor or a call.
class P { has $.b = Buf.new(1, 2); has $.n = 42; has $.s is rw = 42; has Int $.i is rw = 1; method h { 42 } }
{
    my $p = P.new;
    $p.b[0] = 7;
    is-deeply $p.b, Buf.new(7, 2), 'an element of a Buf attribute';
    $p.b[3] = 9;
    is-deeply $p.b, Buf.new(7, 2, 0, 9), 'the Buf grows';
    $p.b[0]++;
    $p.b[1] += 5;
    is-deeply $p.b, Buf.new(8, 7, 0, 9), 'a step and an operator assignment';
    $p.b[0, 1] = 1, 2;
    $p.b[*-1] = 3;
    is-deeply $p.b, Buf.new(1, 2, 0, 3), 'a slice and *-1';
    throws-like { $p.b<a> = 7 }, Exception, message => /'does not support associative indexing'/,
        'a Buf is not associative';
}
{
    my $b = Buf.new(1, 2, 3);
    sub b { $b }
    b()[1..*] = 7, 8, 9;
    is-deeply $b, Buf.new(1, 7, 8), 'an open range of a returned Buf';
    b()[*] = 4, 5, 6;
    is-deeply $b, Buf.new(4, 5, 6), 'all elements of a returned Buf';
    b()[*-1] = 1;
    is-deeply $b, Buf.new(4, 5, 1), 'the last element of a returned Buf';
    throws-like { b()[1] = "x" }, Exception, 'a Str is no element of a Buf';
    is-deeply $b, Buf.new(4, 5, 1), '... and nothing is stored';
    sub i { Blob.new(1, 2) }
    throws-like { i()[1] = 4 }, X::Assignment::RO, 'a returned Blob is immutable';
}

# Index 0 of a value that is no aggregate is its container.
{
    my $p = P.new;
    $p.s[0] = 5;
    is $p.s, 5, 'index 0 of an rw accessor';
    $p.s[0] += 5;
    $p.s[0]++;
    is $p.s, 11, 'operator assignment and step there';
    throws-like { $p.s[1] = 5 }, X::OutOfRange, 'any other index is out of range';
    throws-like { $p.n[0] = 5 }, X::Assignment::RO, 'a readonly accessor refuses';
    throws-like { $p.i[0] = "x" }, X::TypeCheck::Assignment, 'the attribute checks its type';
    throws-like { P.new.h[0] = 5 }, X::Assignment::RO, 'a method result refuses';

    my $x = 3;
    sub rw is rw { $x }
    rw()[0] = 5;
    is $x, 5, 'index 0 of an rw routine';
    rw()[0]++;
    is $x, 6, '... stepped';
    sub f { 42 }
    throws-like { f()[0] = 5 }, X::Assignment::RO, 'a returned value refuses';
    throws-like { f()[1] = 5 }, X::OutOfRange, '... and is out of range elsewhere';
    throws-like { f()<a> = 5 }, Exception, message => /'does not support associative indexing'/,
        '... and is not associative';
    throws-like { f()[0]++ }, X::Multi::NoMatch, '... and has no container to step';
    sub t { Int }
    throws-like { t()[0] = 5 }, X::Assignment::RO, 'a returned type object refuses';
}
{
    my $x = 3;
    $x[0]++;
    is $x, 4, 'a step of $x[0] is a step of $x';
    is $x[0]++, 4, '... answering the old value';
    is ++$x[0], 6, '... or the new one';
    $x[0]--;
    is $x, 5, '... and down';
    my \k = 3;
    throws-like { k[0] = 4 }, X::Assignment::RO, 'a term bound to a value refuses';
    is k, 3, '... and keeps it';
}

# Indices counted from the end, and slices, of a returned array.
{
    my @a = 1, 2;
    sub a { @a }
    a()[*-1] = 5;
    is-deeply @a, [1, 5], 'the last element';
    a()[1..*] = 7, 8;
    is-deeply @a, [1, 7], 'an open range stops at the end';
    a()[*] = 8, 9;
    is-deeply @a, [8, 9], 'every element';
    a()[*-1, 0] = 7, 8;
    is-deeply @a, [8, 7], 'a list of indices';
    a()[0..1] = 1, 2;
    is-deeply @a, [1, 2], 'a range';
    throws-like { a()[*-5] = 7 }, X::OutOfRange, 'before the first element';
    my %h = a => 1;
    sub h { %h }
    throws-like { h(){*} = 5 }, Exception, message => /'non-deterministic'/, 'every key of a hash';
    is-deeply %h, {a => 1}, '... stores nothing';
}

# A routine called without parentheses.
{
    my @a = 1, 2;
    my %h;
    sub a { @a }
    sub h { %h }
    a[0] = 7;
    is-deeply @a, [7, 2], 'f[0] = v stores into what f returns';
    h<k> = 1;
    is-deeply %h, {k => 1}, 'f<k> = v too';
}

# A conditional.
{
    my $x = 3;
    my $u;
    (1 ?? $x !! 0)[0] = 5;
    is $x, 5, 'index 0 of the variable a conditional chooses';
    ($u // $x)[0]++;
    is $x, 6, '... stepped';
    my $v;
    ($u // $v)[1] = 5;
    is-deeply $v, [Any, 5], 'the chosen variable is vivified';
}

# The value a loop parameter gives a conditional argument, with a later loop
# whose parameter has the same name.
{
    class S { has $.v }
    my @v;
    for ^3 -> $i { @v.push: S.new(v => $i == 2 ?? Nil !! $i).v }
    for ^2 -> $i { EVAL '$i' }
    is-deeply @v, [0, 1, Any], 'a conditional named argument reads the loop parameter';
}

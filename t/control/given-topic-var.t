use Test;

# #20049: `.VAR` of a `given`/`for` topic stays inside the block, and a
# `given` topic bound to a value (not a container) has no Scalar, so its
# `.VAR` is the value itself. Expectations are rakudo 2026.11's.

plan 17;

{
    $_ = (1, 2);
    given (3, 4) { $_.VAR }
    is $_.raku, '$(1, 2)', '.VAR inside given leaves the outer topic alone';
}
{
    $_ = 5;
    given 3 { .VAR }
    is $_, 5, '... the method spelling too';
}
{
    $_ = 5;
    given 3 { my $v = $_.VAR; is $v.raku, '3', '... and the reflected value is the given topic' }
    is $_, 5, '... when the .VAR result is kept';
}
{
    $_ = 5;
    for 7, 8 { $_.VAR }
    is $_, 5, '.VAR inside a for loop leaves the outer topic alone';
}
{
    sub f { for 7, 8 { $_.VAR }; $_ }
    $_ = 5;
    nok f().defined, 'a routine keeps its own topic after a loop reads .VAR';
    is $_, 5, '... and the caller keeps its topic';
}
{
    my $x = 1;
    given $x { $_.VAR; $_ = 9 }
    is $x, 9, 'a given over a variable still aliases it after .VAR';
}

# A topic bound to a value has no container.
{
    sub g { 3 }
    given 3 { is .VAR.^name, 'Int', 'given over a literal' }
    given (3, 4) { is .VAR.^name, 'List', 'given over a list' }
    given g() { is .VAR.^name, 'Int', 'given over a routine result' }
    my @a = 1, 2;
    given @a { is .VAR.^name, 'Array', 'given over an array' }
    with 3 { is .VAR.^name, 'Int', 'with over a literal' }
}

# A topic over a container reflects that container.
{
    my $x = 4;
    given $x { is .VAR.name, '$x', 'given over a variable' }
    my @a = 1, 2;
    given @a[0] { is .VAR.^name, 'Scalar', 'given over an element' }
    given $[1, 2] { is .VAR.^name, 'Scalar', 'given over an itemized array' }
    given (my $y = 3) { $_ = 5 }
    is $y, 5, 'a parenthesized declaration topic is aliased rw';
}

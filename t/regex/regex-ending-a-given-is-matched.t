use Test;

# A regex literal in sink context is matched against `$_`, also where it ends
# the block or the statement of a `given`, `when` or `with`.

plan 20;

{
    /(\w)\=(\w)/ given 'k=v';
    is "$0$1", 'kv', 'a statement with a given modifier';
}
{
    /a/ with 'ab';
    is $/, 'a', 'a statement with a with modifier';
}
{
    given 'ab' { /a/ }
    is $/, 'a', 'a given block';
}
{
    with 'ab' { /a/ }
    is $/, 'a', 'a with block';
}
{
    given 'ab' { when 'ab' { /b/ } }
    is $/, 'b', 'a when clause';
}
{
    given 'ab' { when 'x' { /a/ }; default { /b/ } }
    is $/, 'b', 'a default clause';
}
{
    given 'ab' { when 'ab' { /b/ }; default { my $x = 1 } }
    is $/, 'b', 'a when clause that is not the last one';
}
{
    given 'ab' { if 1 { /a/ } else { /b/ } }
    is $/, 'a', 'a branch of an if';
}
{
    given 'ab' { { /a/ } }
    is $/, 'a', 'a bare block';
}
{
    given 'ab' { given 'cd' { /c/ } }
    is $/, 'c', 'a nested given';
}
{
    given 'ab' { given 'cd' { /c/ }; my $x = 1 }
    is $/, 'c', 'a nested given with a statement behind it';
}
{
    given 'ab' { LEAVE { my $x = 1 }; /a/ }
    is $/, 'a', 'a block with a LEAVE phaser';
}
{
    given 'ab' { CATCH { default { } }; /a/ }
    is $/, 'a', 'a block with a CATCH';
}
{
    given 'ab' -> $_ { /a/ }
    is $/, 'a', 'a pointy block';
}
{
    for 1 { given 'ab' { /a/ } }
    is $/, 'a', 'the last statement of a loop body';
}
{
    # `is` waits for the run: ahead of it there is no plan yet.
    my $found = BEGIN { given 'ab' { /a/ }; ~$/ };
    is $found, 'a', 'a statement of a BEGIN block';
}

# As a value, the regex is the regex.
sub last-value { given 'ab' { /a/ } }
isa-ok last-value(), Regex, 'the last statement of a routine is its value';
isa-ok (do given 'ab' { /a/ }), Regex, 'the value of a do given';
sub not-last { /(b)/ given 'ab'; ~$0 }
is not-last(), 'b', 'a statement of a routine';
sub declares { given 'ab' { regex { a } }; $/ }
nok declares().defined, 'a regex declaration matches nothing';

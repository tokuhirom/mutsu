use Test;

plan 28;

# The names a declaration list binds hide the math constants.
{
    my (\e, \pi) := (1, 2);
    is-deeply (e, pi), (1, 2), 'sigilless e and pi of a list';
}
{
    my ($a, \tau) := (1, 2);
    is tau + $a, 3, 'mixed with a scalar';
}
is-approx tau, 6.283185307, 'the constant is back after the block';

# {YOU_ARE_HERE} is refused in any block.
for 'sub f { 1; {YOU_ARE_HERE} }', 'if 1 { {YOU_ARE_HERE} }', '{YOU_ARE_HERE}' -> $src {
    throws-like { EVAL $src }, X::Syntax::Reserved, "refused: $src";
}

# The line of a block is the line of its first statement.
{
    my $from = $?LINE;
    my $b = {
        1
    }
    my $p = -> $x {

        $x
    }
    is $b.line, $from + 2, '.line of a block';
    is $p.line, $from + 4, '.line of a pointy block';
}

# A BEGIN of an EVAL does not leave its variable read-only.
is EVAL(q[my $x = 1; BEGIN { $x = 5 }; $x = 7; $x]), 7, 'a variable a BEGIN wrote';

{
    sub evaluate($x) { EVAL q[my $x; BEGIN { $x = 5 }; $x = 7; $x] }
    is evaluate(1), 7, 'its variable is not the parameter around the EVAL';
}

# The match regex ends at its delimiter: `$` before it is the anchor.
is (/a/.raku, /b$/.raku).join(' '), '/a/ /b$/', '.raku on a regex that ends in $';
is-deeply (1, /b$/).elems, 2, 'after a comma';
is ("xb" ~~ /b$/).Str, 'b', 'and the anchor matches';
ok "xb" ~~ m/b$/, 'the m// form';
is /^.*$/.raku.EVAL.raku, '/^.*$/', 'a chain of calls';

# An unclosed quote names the line it starts on.
for (
    ["\"hello;",  "double quotes",       "'\"'"],
    ["‘hello;",   "curly single quotes", "\"’\""],
    ["“hello;",   "curly double quotes", "'”'"],
    ["｢hello;",   "corner quotes",       "'｣'"],
) -> [$open, $what, $goal] {
    try EVAL "1;\n\nsay $open\nsay 2;";
    isa-ok $!, X::Comp::FailGoal, "unclosed $what";
    is $!.message,
        "Unable to parse expression in $what; couldn't find final $goal (corresponding starter was at line 3)",
        "the message for $what";
}

# What the exceptions tell.
{
    try EVAL q[@undeclared-here];
    is $!.what, 'Variable', 'X::Undeclared.what of a variable';
    is $!.symbol, '@undeclared-here', '.symbol of it';
}
{
    sub typed(Int $n) { $n }
    my $v = "str";
    throws-like { typed($v) }, X::TypeCheck::Binding::Parameter,
        'the parameter is the .symbol', symbol => '$n', got => 'str';
    my &again = -> Int $m { $m };
    throws-like { again($v) }, X::TypeCheck::Binding::Parameter,
        'also of a pointy block', symbol => '$m';
    throws-like 'my sub f(Int $n) { }; my $v = "a"; f($v)', X::TypeCheck::Binding::Parameter,
        'and in an EVAL', symbol => '$n';
}

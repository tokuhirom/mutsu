use Test;

# Binding (`:=`) to a sigilless `constant` at statement level must raise,
# not silently no-op. Previously `name := value` for a bareword LHS parsed
# into a meaningless block `{ name; value }` that evaluated both sides and
# discarded the bind, so the error never fired.

plan 15;

{
    constant baka = 42;
    my $ok = 0;
    $ok++ if baka == 42;
    try { EVAL 'baka := 23' };
    $ok++ if $!;            # the bind must throw
    $ok++ if baka == 42;    # ... and leave the constant unchanged
    is $ok, 3, 'binding an Int to a constant throws and does not change it';
}

{
    constant wibble = 42;
    my $ok = 0;
    $ok++ if wibble == 42;
    try { EVAL 'wibble := { 23 }' };
    $ok++ if $!;
    $ok++ if wibble == 42;
    is $ok, 3, 'binding a block to a constant throws and does not change it';
}

# Assignment to a constant already raised; keep it covered here too.
{
    constant wobble = 7;
    dies-ok { EVAL 'wobble = 99' }, 'assigning to a constant dies';
    is wobble, 7, 'constant value is preserved after a failed assignment';
}

# A sigilless `\term` is readonly as well; reading it still works.
{
    my \term = 5;
    is term, 5, 'sigilless term reads back its value';
    dies-ok { EVAL 'term := 6' }, 'rebinding a sigilless term dies';
}

# The error is a compile-time one, also for the scope around an `EVAL`.
{
    constant outer = 1;
    my \term = 5;
    throws-like 'outer := 2', X::Bind::Rebind, 'a constant around the EVAL';
    throws-like 'term := 2', X::Bind::Rebind, 'a term around the EVAL';
    sub f(\param) { EVAL 'param := 2' }
    throws-like { f 1 }, X::Bind::Rebind, 'a sigilless parameter';
    my $x = 1;
    throws-like 'say($x := 2)', X::Bind, 'a variable, inside an expression';
    is EVAL('my $y; my $z = 3; ($y := $z) + 1'), 4, 'a variable of the EVAL can be bound there';
}

# In an expression as well.
throws-like 'my \t = 5; my $r = (t := 2)', X::Bind::Rebind, 'a term in parentheses';
throws-like 'my \t = 5; say(t := 2)', X::Bind::Rebind, 'a term in an argument';
throws-like 'my \t = 5; say 1, (t := 2)', X::Bind::Rebind, 'a term in a listop argument';
throws-like 'constant c = 5; say(c := 2)', X::Bind::Rebind, 'a constant in an argument';

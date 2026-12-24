use Test;

# `OUTER::` counts the blocks that are written, whatever form of a control
# statement they belong to (#23597).

plan 37;

my $d = 1;
{
    my $d = 2;
    my @s;
    @s = do { if 1 { ($OUTER::d // 'none', $OUTER::OUTER::d) } };
    is "@s[]", 'none 2', 'if in a do block';
    if 1 -> $x { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'if with a parameter';
    if 1 -> Int $x { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'if with a typed parameter';
    if 1 -> $x is copy { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'if with a copy parameter';
    if 0 { } elsif 1 { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'elsif';
    if 0 { } elsif 0 { } elsif 4 -> $x { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'a second elsif, with a parameter';
    if 0 { } elsif 0 { } else { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'else after elsif';
    if 0 { } else { if 1 { @s = $OUTER::OUTER::d, $OUTER::OUTER::OUTER::d } }
    is "@s[]", '2 1', 'a written if in an else is a block of its own';
    with 1 { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'with';
    with 1 -> $x { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'with and a parameter';
    with Any { } orwith 1 { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'orwith';
    without Any { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'without';
    my $i = 0;
    while $i++ < 1 -> $x { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'while with a parameter';
    -> $x { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d } if 1;
    is "@s[]", '2 1', 'a pointy block under an if modifier';

    @s = do if 1 { my $d = 3; ($OUTER::d, $OUTER::OUTER::d) };
    is "@s[]", '2 1', 'do if';
    @s = do unless 0 { my $d = 3; ($OUTER::d, $OUTER::OUTER::d) };
    is "@s[]", '2 1', 'do unless';
    @s = do if 0 { } elsif 1 { my $d = 3; ($OUTER::d, $OUTER::OUTER::d) };
    is "@s[]", '2 1', 'do if with elsif';
    @s = do with 1 { my $d = 3; ($OUTER::d, $OUTER::OUTER::d) };
    is "@s[]", '2 1', 'do with';
    @s = do given 1 -> $x { my $d = 3; ($OUTER::d, $OUTER::OUTER::d) };
    is "@s[]", '2 1', 'do given with a parameter';

    { CATCH { default { } }; my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'a block with a CATCH';
    { CATCH { default { } }; LEAVE { }; my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'a block with a CATCH and a LEAVE';
    do { CATCH { default { } }; my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'a do block with a CATCH';
    try { LEAVE { }; my $d = 3; @s[0] = $OUTER::d; @s[1] = $OUTER::OUTER::d; CATCH { default { } } }
    is "@s[]", '2 1', 'a try with a CATCH and a LEAVE';
    if 1 { CATCH { default { } }; my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'an if with a CATCH';
    react { my $d = 3; @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'react';
    react { @s = $OUTER::d, $OUTER::OUTER::d }
    is "@s[]", '2 1', 'react that declares nothing';
}

sub with-catch {
    my $d = 2;
    CATCH { default { } }
    { my $d = 3; "$OUTER::d $OUTER::OUTER::d" }
}
is with-catch(), '2 1', 'a block in a routine with a CATCH';

my $x = 1;
if 5 -> $x { is $OUTER::x, 1, 'the block of the parameter is not its own OUTER' }
if 5 -> $x { { is "$OUTER::x $OUTER::OUTER::x", '5 1', 'the parameter belongs to the block' } }
if 5 -> $x { is OUTER::<$x>, 1, 'OUTER::<$x>' }
if 5 -> $x { $OUTER::x = 8 }
is $x, 8, 'a store through OUTER:: past a parameter';
$x = 1;
if 5 -> $y { my $x = 2; $OUTER::x++ }
is $x, 2, 'a step through OUTER:: past a shadowing variable';
if 5 -> $y { ok OUTER::.keys.grep('$d'), 'OUTER::.keys' }
if 0 { } elsif 5 { ok OUTER::.keys.grep('$d'), 'OUTER::.keys in an elsif' }

is EVAL(q[{ my $a = 1; sub f { $OUTER::a }; f() }]), 1, 'a sub in the last block of an EVAL';
is EVAL(q[{ my $a = 1; sub f { my $a = 2; $OUTER::a = 7 }; f(); $a }]), 7,
    'a write from that sub';
is (sub { { my $a = 1; sub f { $OUTER::a }; f() } })(), 1, 'a sub in the last block of a sub';

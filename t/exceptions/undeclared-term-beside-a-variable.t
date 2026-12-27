use Test;

# A variable declares no term of its bare name (#24732): `c` is not `$c`.
# rakudo refuses the unit before any of it runs, and names the variable.

plan 28;

sub message(Str $code) {
    my $error = '';
    try {
        EVAL $code;
        CATCH { default { $error = .message.lines.map(*.trim).join(' ') } }
    }
    $error
}

is message(q[my $foo = 5; foo]).contains('foo used at line 1'), True, 'a longer name';

for (
    'my $c = 5; my $x = c',            'a scalar',
    'my @c = 5; my $x = c',            'an array',
    'my %c = a => 5; my $x = c',       'a hash',
    'my $c = 5; my $x = c.uc',         'as an invocant',
    'my $c = 5; my $x = c + 1',        'as an operand',
    'my $c = 5; my $x = "{c}"',        'in a string',
    'my $c = 5; my $f = { c }',        'in a block that never runs',
    'my $c = 5; $c = 6; my $x = c',    'after an assignment',
    'state $c = 5; my $x = c',         'a state variable',
    'sub f($c) { c }',                 'a parameter',
    'my $f = -> $c { c }',             'a parameter of a pointy block',
    'for 1 -> $c { c }',               'the variable of a loop',
    'if 1 -> $c { c }',                'the variable of an if',
    'our $c = 5; my $x = c',           'a package variable',
    'constant $c = 5; my $x = c',      'a constant with a sigil',
    'our $C = 5; my $x = C',           'a package variable in capitals',
) -> $code, $what {
    like message($code), /'Undeclared' .* <|w><[cC]>' used at line 1'/, $what;
}

like message('my $c = 5; my $x = c'), /"Did you mean '\$c'"/, 'the variable is suggested';
like message('my @c = 5; my $x = c'), /"Did you mean '\@c'"/, 'and so is an array';

{
    my $k = 'caller';
    like message-here(), /'Undeclared' .* <|w>k' used at line 1'/, 'a variable around the EVAL';
    sub message-here() {
        my $error = '';
        try { EVAL 'k'; CATCH { default { $error = .message } } }
        $error
    }
}

nok (try { EVAL 'my $c = 5; c = 6; 1' }), 'an assignment to the bare name is refused';

# What does declare the term, beside a variable of the same name.
is EVAL('my $c = 5; my \c = 6; c'), 6, 'a sigilless variable';
is EVAL('my $c = 5; sub c { 7 }; c'), 7, 'a routine';
is EVAL('my $c = 5; my &c = { 8 }; c'), 8, 'a code variable';
is EVAL('my $c = 5; my class c { }; c.^name'), 'c', 'a class';
is EVAL('my $c = 5; my enum E <c d>; c.value'), 0, 'an enum value';
is EVAL('my $c = 5; sub f(\c) { c }; f(9)'), 9, 'a sigilless parameter';
is EVAL('my $c = 5; my %h = c => 1; %h<c>'), 1, 'a pair key is no term';

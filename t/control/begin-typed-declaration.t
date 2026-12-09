use v6;
use Test;

# ADR-20414: a bare `BEGIN my T $x = ...` plain but for its type (a core type,
# a composed class, or a native element type of an array) runs at parse time
# as `BEGIN my $x = ...` does, starting from its typed container. A scalar a
# `BEGIN` declared stays a writable container when a later `BEGIN` reaches it.
# Every expectation is what rakudo prints.

plan 19;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGINs: their output precedes it only if they ran
# at parse time.
for (
    'BEGIN my Int $x = 5; BEGIN say $x; 1 +;', "5\n", 'a typed scalar',
    'BEGIN my uint8 @a = 1, 300; BEGIN say @a; 1 +;', "[1 44]\n", 'a native array',
    'BEGIN my Str @a = <a b>; BEGIN say @a.of.^name; 1 +;', "Str\n", 'a typed array',
    '{ BEGIN my Int $x = 7; BEGIN say $x; 1 +; }', "7\n", 'a nested typed scalar',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what declared by a bare BEGIN: it runs at parse time";
}

{
    my %r = run-code 'BEGIN my Int $x = "a"; say "ran"';
    ok %r<err>.contains('Type check failed'), 'a value of the wrong type fails at BEGIN time';
    is %r<out>, '', 'and the program does not run';
}

BEGIN my Int $i = 5;
BEGIN $i++;
is $i, 6, 'a later BEGIN updates the typed scalar';
$i = 9;
is $i, 9, 'the unit assigns to it';
is $i.VAR.of.^name, 'Int', 'it keeps its type';
throws-like { $i = 'x' }, X::TypeCheck::Assignment, 'and checks it';
$i = Nil;
is $i.raku, 'Int', 'Nil resets it to its type object';

BEGIN my Int $u;
is $u.raku, 'Int', 'with no initializer it holds its type object';

BEGIN my uint8 @E = map *.ord, '0' .. '2';
is @E.^name, 'array[uint8]', 'a native array is a native array';
is @E.join(','), '48,49,50', 'holding its values';

BEGIN my $p = 5;
BEGIN my $seen = $p + 1;
$p = 7;
is $p, 7, 'an untyped scalar a later BEGIN reached stays assignable';
is $p.VAR.^name, 'Scalar', 'and is a Scalar';

{
    BEGIN my $n = 1;
    BEGIN $n += 1;
    $n = 10;
    is $n, 10, 'so does a nested one';
}

{
    BEGIN my Int $n = 1;
    BEGIN $n += 1;
    is $n, 2, 'a nested typed one sees the later BEGIN';
    throws-like { $n = 'x' }, X::TypeCheck::Assignment, 'and keeps its type';
}

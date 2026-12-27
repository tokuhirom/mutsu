use v6;
use Test;

# Answers that rakudo's own tests (`t/02-rakudo`) check.

plan 14;

sub run-code($code, *@args) {
    my $proc = run $*EXECUTABLE, '-e', $code, |@args, :out, :err;
    $proc.err.slurp(:close);
    $proc.out.slurp(:close)
}

is run-code('constant &MAIN = sub { say "main" }'), "main\n", '`constant &MAIN` is the MAIN of the program';
is run-code('my &MAIN = sub ($x) { say "main $x" }', 'a'), "main a\n", 'and so is `my &MAIN`, with arguments';

{
    my $calls = 0;
    class S { method Str { $calls++; 'c' } }
    ok S.new eq any('a', 'b', 'c'), 'an object compared with a Junction';
    is $calls, 3, 'is stringified for each eigenstate';
}
{
    class C { method type { Int(::?CLASS).^name } }
    is C.type, 'Int(C)', '`Int(::?CLASS)` is a coercion type';
}
{
    my @a := array[int].new(1, 2, 3);
    for @a <-> int $x is copy { $x++ }
    is @a.join(' '), '2 3 4', 'a `<->` block ignores `is copy`';
}
{
    my $seen;
    { ENTER my \t = 5; $seen = t }
    is $seen, 5, 'a term that an ENTER declares';
    my $y = 1;
    { ENTER my \u = $y; $seen = u }
    is $seen, 1, 'from a variable as well';
}
{
    my $failure = Failure.new('x');
    my $err = run $*EXECUTABLE, '-e', 'dd Failure.new("x")', :out, :err;
    my $text = $err.err.slurp(:close) ~ $err.out.slurp(:close);
    nok $text.contains('backtrace'), '`dd` of a Failure shows no backtrace';
    $failure.so;
}

sub refused($code, $what) {
    my $error;
    try { EVAL $code; CATCH { default { $error = $_ } } }
    ok $error.defined, $what;
    $error
}

like refused('say ::?NOPE', 'an unknown `::?NAME` is refused').message, /'No such symbol'/, 'with its name';
like refused('use MONKEY-TYPING; class Aug { class B { } }; augment class Aug { class B { } }',
    'an augment that declares a type again is refused').message, /Redeclaration/, 'as a redeclaration';
lives-ok { EVAL 'use MONKEY-TYPING; class Aug2 { class B { } }; augment class Aug2 { class C { } }; 1' },
    'one that declares another type is accepted';

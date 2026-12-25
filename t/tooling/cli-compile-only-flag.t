use v6;
use Test;

# `-c` compiles the program, runs its BEGIN prologue and CHECK phasers, prints
# `Syntax OK` and runs nothing else: no INIT, no mainline, no END (mutsu#14929,
# the `static` distribution's `$*EXECUTABLE -c -e ...` gate).
plan 21;

sub compile-only(Str $code) {
  my $p = run $*EXECUTABLE, '-c', '-e', $code, :out, :err;
  ($p.exitcode, $p.out.slurp(:close), $p.err.slurp(:close))
}

my ($code, $out, $err) = compile-only('say "main"; BEGIN { say "begin" }; CHECK { say "check" }; INIT { say "init" }; END { say "end" }');
is $code, 0, 'exits 0';
is $out, "begin\ncheck\nSyntax OK\n", 'BEGIN and CHECK ran, then Syntax OK; nothing else';

($code, $out) = compile-only('CHECK { say "c1" }; CHECK { say "c2" }; say "main"');
is $out, "c2\nc1\nSyntax OK\n", 'CHECK phasers run last-declared first';

($code, $out) = compile-only('sub f { 1 }; say f(); die "not run"');
is $code, 0, 'a mainline that would die is never run';
is $out, "Syntax OK\n", 'and prints only Syntax OK';

($code, $out, $err) = compile-only('sub f( {');
is $code, 1, 'a syntax error exits 1';
unlike $out, /'Syntax OK'/, 'and does not claim Syntax OK';
like $err, /'SORRY'|'Confused'|'Missing'/, 'and reports the error';

($code, $out) = compile-only('BEGIN { say "only begin" }');
is $out, "only begin\nSyntax OK\n", 'a unit with just a BEGIN';

# Nothing of the mainline or of a package body runs.
for (
  'sub MAIN { say "main" }' => 'MAIN is not called',
  'LEAVE say 1; KEEP say 2; UNDO say 3; ENTER say 4' => 'no block phaser of the unit runs',
  'my $f = "x".IO; LEAVE $f.nosuch' => 'one that would die neither',
  'module K { say 1; our $x = say 2 }' => 'a module body does not run',
  'class A { my $y = say 1; say 2; method m { } }' => 'nor a class body',
  'my Int $t = 1; package K { my Int $z = $t }' => 'nor a typed variable of a package',
  'our proto f($) {*}; our multi f(Int $x) { }' => 'the candidates of a proto are declared',
) -> (:key($code), :value($name)) {
  is compile-only($code)[1], "Syntax OK\n", $name;
}
is compile-only('if 1 { CHECK say 1; say 2 }')[1], "1\nSyntax OK\n", 'a CHECK in a block runs';
is compile-only('module K { sub g { CHECK say 1 }; say 2 }')[1], "1\nSyntax OK\n",
  'one in a sub of a module too';
is compile-only('my $x = CHECK { 5 }; my $y = INIT { say 5 }')[1], "Syntax OK\n",
  'one that is a value, but no INIT';
is compile-only('my Int:D $x = 5; CHECK say $x.defined')[1], "False\nSyntax OK\n",
  'a variable has no value yet';
is compile-only('CHECK die 3; LEAVE say 4')[0], 1, 'a CHECK that dies fails the check';

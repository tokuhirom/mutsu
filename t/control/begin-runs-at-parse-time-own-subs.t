use v6;
use Test;

# ADR-20166: a top-level `BEGIN` of the program that declares and calls its
# own `sub` runs at parse time. The `sub` is lexical to the BEGIN block: the
# unit does not see it afterwards, and a unit routine of the same name keeps
# answering outside the block. Every expectation is what rakudo prints.

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

{
    my %r = run-code 'BEGIN { sub boom { 42 }; say boom() }; 1 +;';
    is %r<out>, "42\n", 'a BEGIN calling its own sub runs at parse time';
}

{
    my %r = run-code 'BEGIN { sub boom { 42 } }; say boom();';
    like %r<err>, /'Undeclared routine'/, 'the sub is not visible to the unit after the BEGIN';
    is %r<out>, '', '... which is a compile-time error';
}

{
    my %r = run-code 'sub boom { 1 }; BEGIN { sub boom { 2 }; say boom() }; say boom();';
    is %r<out>, "2\n1\n", 'a unit routine of the same name is not replaced';
}

my @log;
BEGIN { sub helper($x) { $x * 2 }; @log.push(helper(21)) }
is @log[0], 42, 'the unit sees what the BEGIN did with its sub';

BEGIN { sub twice($x) { $x ~ $x }; sub thrice($x) { twice($x) ~ $x }; @log.push(thrice('a')) }
is @log[1], 'aaa', 'own subs may call each other';

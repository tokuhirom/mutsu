use v6;
use Test;

# ADR-20166 slices 1 and 2: a top-level `BEGIN` of the program runs when the
# parser reaches it, also when its body makes a closure that captures no
# variable of the unit (`{ .Str }`, `*.Str`), and when it reads `$*REPO`
# before any `use lib` of the unit. A syntax error after the `BEGIN` shows
# it: the `BEGIN` ran at parse time only if its output precedes the error.
# Every expectation is what rakudo prints.

plan 14;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

{
    my %r = run-code 'my $s; BEGIN { $s = (1,2).map({ .Str }).join(" "); say $s }; 1 +;';
    is %r<out>, "1 2\n", 'a block reading its own topic: the BEGIN runs at parse time';
    like %r<err>, /'Missing required term'/, '... before the syntax error is reported';
}

{
    my %r = run-code 'my $s; BEGIN { $s = (1,2).map(*.Str).join(","); say $s }; 1 +;';
    is %r<out>, "1,2\n", 'a WhateverCode: the BEGIN runs at parse time';
}

{
    my %r = run-code 'my $s; BEGIN { $s = (1,2).map(-> $x { $x * 2 }).join(","); say $s }; 1 +;';
    is %r<out>, "2,4\n", 'a pointy block over its own parameter: the BEGIN runs at parse time';
}

{
    my %r = run-code 'BEGIN { say $*REPO.repo-chain.elems > 0 }; 1 +;';
    is %r<out>, "True\n", '$*REPO before any use lib: the BEGIN runs at parse time';
}

{
    # The values the parse-time BEGIN left are the unit's at run time.
    my %r = run-code 'my $s; BEGIN $s = (1,2).map({ .Str }).join(" "); say $s;';
    is %r<out>, "1 2\n", 'the unit sees what the parse-time BEGIN stored';
}

{
    my %r = run-code 'my $n; BEGIN $n = $*REPO.repo-chain.elems; say $n == $*REPO.repo-chain.elems;';
    is %r<out>, "True\n", '$*REPO read at parse time is the chain the unit runs with';
}

{
    # After a `use lib`, $*REPO is the chain that includes it, which the
    # prologue registers: the BEGIN reads it there.
    my %r = run-code 'use lib "t/lib"; my $s; BEGIN $s = $*REPO.repo-chain[0].Str; say $s.ends-with("t/lib");';
    is %r<out>, "True\n", 'after a use lib, the BEGIN sees the path it added';
}

{
    # The slang `use` after such a BEGIN loads at parse time in source order,
    # after the BEGIN (no ADR-17558 §7.20 carve-out needed for it).
    my %r = run-code q:to/CODE/;
        my $s;
        BEGIN { $s = (1,2).map({ .Str }).join(" "); say "begin" }
        use ParseTimeDeclaratorSlang;
        class G { counted hello { 'hi' } }
        say G.hello;
        say $s;
        CODE
    is %r<out>, "begin\nhi\n1 2\n", 'a slang use after the BEGIN works';
    is %r<exitcode>, 0, '... and the program succeeds';
}

# A closure over a unit variable runs at parse time since slice 3
# (t/control/begin-runs-at-parse-time-unit-pad.t); a write to the unit's `$_`
# still keeps the BEGIN in the prologue. Both run, as on rakudo.
{
    my %r = run-code 'my $s = 0; BEGIN { $s = 1; say (1,2).map({ $_ + $s }) }; say "run";';
    is %r<out>, "(2 3)\nrun\n", 'a closure over a unit variable runs';
}

{
    my %r = run-code 'BEGIN { $_ = 5; say $_ }; say "run";';
    is %r<out>, "5\nrun\n", 'a BEGIN writing $_ still runs';
}

{
    my %r = run-code 'my @a; BEGIN { @a = (1,2,3).grep({ $_ > 1 }) }; say @a;';
    is %r<out>, "[2 3]\n", 'a grep block filling a unit array';
}

{
    my %r = run-code 'my %h; BEGIN { %h = (a => 1, b => 2).map({ .key => .value * 10 }) }; say %h<b>;';
    is %r<out>, "20\n", 'a map block filling a unit hash';
}

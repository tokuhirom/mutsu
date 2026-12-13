use Test;

# A unit's leading `use` no longer gives every later type a forward shell:
# the BEGIN prologue's end and the check-code point run nothing when the parse
# queued no check code, so a role composed into a class runs its body once
# (#21526, cause 1). Run in a child so the output shows every run, including
# one that happened before the unit's own variables were initialized.

plan 2;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close) ~ $proc.err.slurp(:close)
}

is run-code('use Test; role R { note "b" }; class C does R { }; note "after"'),
    "b\nafter\n", 'a role body runs once after a leading use';
is run-code('use Test; role R { note "body for {$?CLASS.^name}" }; class C does R { }; class D does R { }; note "after"'),
    "body for C\nbody for D\nafter\n", 'once per composing class, naming $?CLASS';

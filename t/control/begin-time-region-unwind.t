use Test;

# ADR-0041 section 9: a BEGIN-time region temporarily rolls hoisted-but-not-yet-reached
# sub declarations out of the routine registry, so a `&name` reference evaluated
# there sees only what the program has textually reached. If the region's
# closing opcode is skipped because the body threw and the throw was caught, the
# rollback must NOT survive into ordinary execution.
#
# NOTE: rakudo refuses to compile the program below outright ("An exception
# X::AdHoc occurred while evaluating a BEGIN") because it runs BEGIN during
# compilation; mutsu evaluates it at runtime, where `try` does catch it. The
# invariant under test is therefore mutsu-internal: whatever the region hid
# must be back afterwards. (A `constant` initializer that dies is computed at
# parse time and fails the compile, as on rakudo.)

plan 2;

# A BEGIN normally runs at parse time (ADR-20414), where a throw fails the
# whole unit, as it does on rakudo. A prologue effect ahead of it (here a
# regex constant, which the parse-time loader does not compute yet, #20558)
# keeps it in the BEGIN-time prologue, the path whose region unwinding this
# block tests. The token declaring a variable (`:my`) ahead of it in this
# scope keeps it in place rather than lifted into the prologue (the prologue
# cannot declare such a token yet, #13096). The test goes with the prologue
# (ADR-20414).
constant KEEP-IN-PROLOGUE = /x/;
{
    my token keeps-begin-in-place { :my $k; x }
    my $caught = False;
    try {
        BEGIN { die "boom" }
        CATCH { default { $caught = True } }
    }
    ok $caught, 'a throw out of a BEGIN block is caught';
    is after-dead-begin(), "reachable",
       'a sub declared after a caught BEGIN-block throw is still callable';
    sub after-dead-begin() { "reachable" }
}

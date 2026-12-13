use Test;

# A `CATCH` that handles an exception thrown inside a called routine runs in
# that routine's env, before the stack unwinds. An assignment there to the
# outer routine's typed `my` still checks the declared type, and a debug
# build no longer aborts on it (#21880, BDD::Behave's run-config-hooks).

plan 4;

sub thrower { die "boom" }
sub thrower-shadowing { my Str $e = "a"; die "boom" }

sub caught() {
    my Int $e;
    try { thrower(); CATCH { default { $e = 5 } } }
    $e
}
is caught(), 5, 'a CATCH assigns the typed local';

sub caught-shadowed() {
    my Int $e;
    try { thrower-shadowing(); CATCH { default { $e = 6 } } }
    $e
}
is caught-shadowed(), 6, 'also when the thrower declares a same-named variable';

sub caught-mistyped() {
    my Int $e;
    try { thrower(); CATCH { default { $e = "s" } } }
    $e
}
throws-like { caught-mistyped() }, X::TypeCheck::Assignment,
    'a CATCH assignment of the wrong type fails the type check';

sub first-error() {
    my Exception $first-error;
    for 1..2 -> $h {
        try { { die "boom $h" }(); CATCH { default { $first-error //= $_ } } }
    }
    $first-error
}
is first-error().message, 'boom 1', 'a //= in a CATCH keeps the first exception';

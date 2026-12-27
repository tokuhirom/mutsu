use Test;

# `.resume` in a CATCH outside the block that threw.

plan 8;

my @log;
sub p($x) { @log.push($x); $x }
sub trace(&body) { @log = (); body(); @log.join(" ") }

is trace({ CATCH { default { .resume } }; for ^3 { die "o" if $_ == 1; p $_; CONTROL { when CX::Warn { } } }; p "x" }),
    "0 1 2 x", 'past a loop body with a CONTROL';
is trace({ CATCH { default { .resume } }; { die "o"; p 1; CONTROL { default { } } }; p "x" }), "1 x",
    'past a block with a CONTROL';
is trace({ CATCH { default { .resume } }; for ^3 -> $v { p do { die "o" if $v == 1; 6 }; CONTROL { when CX::Warn { } } } }),
    "6 6 6", 'in a do block';

# A `fail` is a `return` for a CONTROL.
sub failing { CONTROL { default { p .^name } }; fail "o" }
is trace({ failing }), "CX::Return", 'CONTROL sees the return of a fail';

# The value of `await`.
my @p = start { 5 };
is (await @p).raku, '(5,)', 'await of an array with one promise is a list';
is (await start { 5 }).raku, '5', 'await of one promise is its value';
is (await start { slip(1, 2) }).raku, slip(1, 2).raku, 'await keeps a Slip';
is (await start { Empty }).raku, 'Empty', 'await keeps Empty';

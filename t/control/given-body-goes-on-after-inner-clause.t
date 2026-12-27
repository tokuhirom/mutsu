use Test;

# A `when` or `default` that matches in a CATCH, or in a block called from a
# `given`, ends its own block only: the `given` goes on with its next statement.

plan 19;

my @log;
sub p($x) { @log.push($x); $x }
sub trace(&body) { @log = (); body(); @log.join(" ") }

is trace({ given 2 { try { die "x"; CATCH { default { p "C" } } }; p "z" } }), "C z",
    'after a try whose CATCH has a default';
is trace({ given 2 { { die "x"; CATCH { default { p "C" } } }; p "z" } }), "C z",
    'after a bare block with a CATCH';
is trace({ with 2 { { sink "a".Int; CATCH { when X::Str::Numeric { p "C" } } }; p "z" } }), "C z",
    'after a built-in\'s exception, in a with';
is trace({ given 2 { -> { die "x"; CATCH { default { p "C" } } }(); p "z" } }), "C z",
    'after a pointy block with a CATCH';
is trace({ given 2 { (1, 2).map({ die "x"; CATCH { default { p "C" } } }).eager; p "z" } }), "C C z",
    'after a map whose block has a CATCH';
is trace({ given 2 { { die "x"; CATCH { default { p "C" } } } for ^2; p "z" } }), "C C z",
    'after a for modifier';
is trace({ given 2 { my $r = do { die "x"; CATCH { default { p "C" } } }; p "z" } }), "C z",
    'after a do block';
is trace({ given 2 { { die "x"; CATCH { default { p "C" } } }; when 2 { p "w" }; p "z" } }), "C w",
    'a later when of the given still matches';
is trace({ given 2 { die "x"; CATCH { default { p "C" } }; p "z" } }), "C",
    'the CATCH of the given itself ends it';

is trace({ given 2 { -> { default { p "D" } }(); p "z" } }), "D z",
    'after a pointy block with a default';
is trace({ given 2 { -> $_ { when 3 { p "D" } }(3); p "z" } }), "D z",
    'after a pointy block with a when';
is trace({ my &f = -> $_ { when 3 { p "D" } }; given 2 { f(3); p "z" } }), "D z",
    'after a block called by name';
is trace({ given 2 { p -> $_ { when 3 { 7 } }(3); when 2 { p "w" }; p "z" } }), "7 w",
    'the value of the called block, and a later when';
is trace({ given 2 { .&{ when 2 { p "D" } }; p "z" } }), "D z",
    'after .&{ }';

# The CATCH of a handler's own body covers all of that body, so what it handles
# is dealt with for the outer block.
is trace({ { die "a"; CATCH { default { p "a"; die "b" }; CATCH { default { p "B" } } } }; p "e" }),
    "a B e", 'a CATCH of a CATCH, for its clause';
is trace({ { die "a"; CATCH { p "a"; die "b"; CATCH { default { p "B" } } } }; p "e" }),
    "a B e", 'for its own statements';
is trace({ { die "a"; CATCH { when 5 { }; CATCH { default { p .message } } } }; p "e" }),
    "a e", 'for the exception no clause took';
is trace({ { warn "a"; CONTROL { default { die "b" }; CATCH { default { p "B" } } } }; p "e" }),
    "B e", 'a CATCH of a CONTROL';

my $done = 0;
my $trigger = Supplier.new;
supply { whenever $trigger { QUIT { when X::AdHoc { } } } }.tap(done => { $done++ });
given 2 { $trigger.quit(X::AdHoc.new); $done++ }
is $done, 2, 'a QUIT clause ends the supply, not the given';

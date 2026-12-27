use Test;

# A CATCH or CONTROL beside LEAVE, ENTER, KEEP or UNDO in an inner block.

plan 22;

my @log;
sub p($x) { @log.push($x); $x }
sub trace(&body) { @log = (); body(); @log.join(" ") }
my $t = 1;

is trace({ if $t { LEAVE { p "l" }; CATCH { default { p "C" } }; die "x" }; p "z" }), "C l z", 'if';
is trace({ if !$t { } else { LEAVE { p "l" }; CATCH { default { p "C" } }; die "x" }; p "z" }),
    "C l z", 'else';
is trace({ with $t { LEAVE { p "l" }; CATCH { default { p "C" } }; die "x" }; p "z" }), "C l z", 'with';
is trace({ given $t { LEAVE { p "l" }; CATCH { default { p "C" } }; die "x" }; p "z" }), "C l z", 'given';
is trace({ given $t { when 1 { LEAVE { p "l" }; CATCH { default { p "C" } }; die "x" } }; p "z" }),
    "C l z", 'when';
is trace({ given $t { default { LEAVE { p "l" }; CATCH { default { p "C" } }; die "x" } }; p "z" }),
    "C l z", 'default';
is trace({ if $t { ENTER { p "e" }; CATCH { default { p "C" } }; die "x" } }), "e C", 'ENTER';
is trace({ { UNDO { p "u" }; KEEP { p "k" }; CATCH { default { p "C" } }; die "x" }; p "z" }),
    "C u z", 'UNDO after a handled exception';
is trace({ { UNDO { p "u" }; KEEP { p "k" }; CATCH { default { p "C" } }; 5 }; p "z" }), "k z",
    'KEEP without one';
is trace({ if $t { LEAVE { p "l" }; CONTROL { when CX::Warn { p "W"; .resume } }; warn "x"; p "r" } }),
    "W r l", 'CONTROL';

is trace({ given $t { when 1 { CATCH { default { p "C" } }; die "x" } }; p "z" }), "C z",
    'a CATCH in a when';

is trace({ my $x = "outer"; { my $x = "inner"; LEAVE { p $x }; CATCH { default { } }; die "x" } }),
    "inner", 'LEAVE reads the variable of its own block';
is trace({ { FIRST { p "f" }; CATCH { default { p "C" } }; die "x" }; p "z" }), "f C z", 'FIRST';
is trace({ { LEAVE { p "o" }; { LEAVE { p "i" }; p "b" } } }), "b i o",
    'LEAVE of a block in tail position';

# The value of a block with a handler.
sub in-when    { given 2 { when 2  { CATCH { default { } }; 11 } } }
sub in-default { given 2 { default { CATCH { default { } }; 11 } } }
is in-when(), 11, 'when';
is in-default(), 11, 'default';
is (do { my @l = 1, 2; LEAVE { }; for @l { } }).raku, 'Nil', 'a loop at the end of a block with a LEAVE';

# `take` answers what it takes.
my @got;
my @l = gather {
    @got.push: (do { take 7 if $t });
    @got.push: (try { take 8 });
    @got.push: (do { take 1, 2 if $t });
}
is @got.raku, [7, 8, (1, 2)].raku, 'the value of a block that ends in take';
is @l.raku, [7, 8, (1, 2)].raku, 'and the gathered items';

# `$!` after a CATCH left by a control statement.
for ^1 { try { die "a"; CATCH { default { last } } } }
is $!.message, "a", 'last';
for ^1 { try { die "b"; CATCH { default { next } } } }
is $!.message, "b", 'next';
sub f { try { die "c"; CATCH { default { return 3 } } }; 1 }
is f(), 3, 'return';

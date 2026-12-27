use Test;

# An iteration that the loop body's own CATCH or CONTROL ended is over like any
# other: its NEXT phasers run, after UNDO and LEAVE.

plan 13;

my @log;
sub p($x) { @log.push($x); $x }
sub trace(&body) { @log = (); body(); @log.join(" ") }

is trace({ for ^2 { NEXT { p "n" }; CATCH { default { p "C" } }; die "x" } }), "C n C n", 'for';
is trace({ my $i = 0; while $i++ < 2 { NEXT { p "n" }; CATCH { default { p "C" } }; die "x" } }),
    "C n C n", 'while';
is trace({ for ^2 { LEAVE { p "l" }; NEXT { p "n" }; UNDO { p "u" }; KEEP { p "k" }; CATCH { default { p "C" } }; die "x" } }),
    "C u l n C u l n", 'with the exit phasers';
is trace({ for ^2 { my $y = $_; NEXT { p $y }; CATCH { default { p "C" } }; die "x" } }), "C 0 C 1",
    'NEXT sees the variables of the body';
is trace({ for ^2 { NEXT { p "n" }; CONTROL { when CX::Warn { p "W" } }; warn "x"; p "r" } }),
    "W n W n", 'CONTROL';
is trace({ for ^2 { LEAVE { p "l" }; UNDO { p "u" }; CONTROL { when CX::Warn { p "W" } }; warn "x"; p "r" } }),
    "W u l W u l", 'CONTROL with exit phasers';
is trace({ for ^2 { NEXT { p "n" }; CATCH { default { p "C"; next } }; die "x" } }), "C n C n",
    'a CATCH that says next';
is trace({ for ^2 { NEXT { p "n" }; CATCH { default { p "C"; last } }; die "x" } }), "C",
    'a CATCH that says last';
is trace({ for ^2 { NEXT { p "n" }; CATCH { default { p "C"; .resume } }; die "x"; p "r" } }),
    "C r n C r n", 'a CATCH that resumes';
is trace({ try { for ^2 { NEXT { p "n" }; CATCH { when 5 { } }; die "x" }; CATCH { default { p "O" } } } }),
    "O", 'an exception that an outer CATCH handles runs no NEXT';

# KEEP and UNDO judge the value of the block a body ends with.
my $t = 1;
is trace({ for ^1 { KEEP { p "k" }; UNDO { p "u" }; if $t { 5 } } }), "k", 'a trailing if';
is trace({ for ^1 { KEEP { p "k" }; UNDO { p "u" }; if $t { Nil } else { 5 } } }), "u",
    'a trailing if without a value';
is trace({ my $i = 0; while $i++ < 1 { KEEP { p "k" }; UNDO { p "u" }; given 1 { 5 } } }), "k",
    'a trailing given';

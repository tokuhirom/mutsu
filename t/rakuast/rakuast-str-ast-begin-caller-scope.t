use Test;

# ADR-18342 D2: the compunit `Str.AST` compiles has the calling scope as its
# outer scope, so a `BEGIN` in the string that calls the caller's routines or
# reads its variables runs while `.AST` parses, like any other (#18342).
# Checked against rakudo.

plan 7;

sub twice($v) { $v * 2 }
my @*SEEN;

Q[BEGIN @*SEEN.push: twice(21)].AST;
is-deeply @*SEEN, [42], "a BEGIN calls the caller's routine at .AST time";

our $shared = 5;
Q[BEGIN @*SEEN.push: $shared].AST;
is @*SEEN[*-1], 5, "it reads the caller's our variable";
Q[BEGIN $shared = 6].AST;
is $shared, 6, '... and writes it';

my $r = Q[my $got; BEGIN { $got = twice(4) }; $got].AST;
is $r.EVAL, 8, 'what it left in a unit variable reaches the run';

# The string's own declaration of the name wins over the caller's.
sub which { 'outer' }
is Q[sub which { 'inner' }; my $w; BEGIN { $w = which() }; $w].AST.EVAL, 'inner',
    "the unit's own routine, not the caller's";

# A caller `my` variable is visible with its value and writable. Rakudo agrees
# for these, but reads a lexical its optimizer lowered away as a type object;
# mutsu lowers none away (docs/rakudo-divergences.md C16).
my $lexical = 3;
Q[BEGIN @*SEEN.push: $lexical * 10].AST;
is @*SEEN[*-1], 30, "a caller's my variable";
Q[BEGIN $lexical = 4].AST;
is $lexical, 4, "... written back to the caller's variable";

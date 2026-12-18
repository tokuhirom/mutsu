# An EVAL that declares sub MAIN does not make it the program's entry point;
# later EVALs (with and without routines) keep working (#22586).
use Test;
plan 3;
EVAL 'sub MAIN() { say "eval MAIN ran" }';
my $s = 0;
$s += EVAL "$_ + 1" for ^5;
is $s, 15, 'expression EVALs after a MAIN-declaring EVAL';
EVAL 'our sub helper-x { 42 }';
is EVAL('42'), 42, 'routine-free EVAL';
ok True, 'mainline finished';

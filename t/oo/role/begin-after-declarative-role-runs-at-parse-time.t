use v6;
use Test;

# A role the parse does not compose (a parametric one, say) holds no later
# BEGIN back when composing it runs nothing a program observes: the BEGIN runs
# when the parser reaches it, as on rakudo, so it runs before a later syntax
# error (ADR-20414). A role body with a statement, and a class's role argument
# that calls a routine, still run before a later BEGIN, in rakudo's order.

plan 5;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('role R[$x] { method m { $x } }; BEGIN say "begin"; 1 +;'),
    "begin\n", 'a BEGIN after a parametric role runs at parse time';

is run-code('my role L { method m { 1 } }; role P[::T] does L { has T $.a }; BEGIN say "begin"; 1 +;'),
    "begin\n", 'a BEGIN after a lexical role and a role that does it runs at parse time';

is run-code('role R { say "body" }; class C does R { }; BEGIN say "begin"'),
    "body\nbegin\n", 'a role body runs in the class compose, before a later BEGIN';

is run-code('role R[$x] { method m { $x } }; class C does R[say("arg")] { }; BEGIN say "begin"'),
    "arg\nbegin\n", 'a role argument runs in the class compose, before a later BEGIN';

is run-code('role R[$x] { method m { $x } }; class C does R[3] { }; my $v = 1; BEGIN { $v = C.m }; say $v'),
    "1\n", 'a BEGIN that names a class over a parametric role keeps the unit value order';

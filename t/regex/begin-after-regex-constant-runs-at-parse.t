use Test;

# A constant whose initializer writes a regex is computed when the parser
# reaches it, like any other constant (ADR-20414), so it is no prologue effect:
# a later BEGIN still runs at parse time and sees the constant, as on rakudo.
# The trailing `1 +;` is a compile error, so only parse-time output appears.

plan 3;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.err.slurp(:close);
    $proc.out.slurp(:close)
}

is run-code('constant R = /x/; BEGIN say "parse"; 1 +;'), "parse\n",
    'a BEGIN after a regex constant runs at parse time';
is run-code('constant R = /a/; BEGIN say so "a" ~~ R; 1 +;'), "True\n",
    'the BEGIN sees the regex constant';

constant M = ("ab" ~~ /b/).Str;
is M, 'b', 'a constant computed from a match keeps its value at run time';

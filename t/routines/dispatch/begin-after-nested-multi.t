use v6;
use Test;

# A `multi` candidate of a routine or a block is lexical to it: a closed
# BEGIN after it that does not name it still runs at parse time, as on
# rakudo, while one that names it waits for the prologue (ADR-20414, #20166).
# A trailing syntax error shows whether the BEGIN ran before the parse
# finished.

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('sub s { multi g(Int $x) { 1 } }; BEGIN say "parse"; 1 +;'), "parse\n",
    'a BEGIN after a routine with a multi';
is run-code('{ multi g(Int $x) { 1 }; multi g(Str $x) { 2 } }; BEGIN say "parse"; 1 +;'), "parse\n",
    'a BEGIN after a block with multis';
is run-code('sub s { multi g(Int $x) { 1 }; BEGIN say "nested" }; 1 +;'), "nested\n",
    'a BEGIN of the same scope that does not name it';

my $r;
sub with-multi { multi sub helper(Int) { 'int' }; multi sub helper(Str) { 'str' }; helper(1) ~ helper('x') }
BEGIN $r = 'begin';
is $r, 'begin', 'the value the BEGIN computed';
is with-multi(), 'intstr', 'the candidates dispatch at run time';

my $named;
sub names-it { multi sub helper2(Int) { 'int' }; BEGIN $named = helper2(5) }
is $named, 'int', 'a BEGIN naming the candidate still reaches it';

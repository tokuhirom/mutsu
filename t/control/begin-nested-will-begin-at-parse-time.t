use v6;
use Test;

# ADR-20414: a `will begin` of a variable declared in a block or a routine of
# the program runs at parse time, with `$_` bound to the variable's
# container, and is no BEGIN-time prologue effect for a later `BEGIN`. Every
# expectation is what rakudo prints.

plan 7;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after it: its output precedes the error only if it ran at
# parse time.
is run-code('{ my $b will begin { say "early" } }; 1 +;'), "early\n",
    'a nested will begin runs at parse time';
is run-code('{ my $b will begin { 1 } }; BEGIN say "later"; 1 +;'), "later\n",
    'a BEGIN after it runs at parse time too';

my @log;
{
    BEGIN @log.push('a');
    my $v will begin { @log.push('b') };
    BEGIN @log.push('c');
}
is @log.join, 'abc', 'it keeps source order with the BEGINs around it';

my $outer = '';
sub f {
    my $inner will begin { $_ = 7; $outer ~= 'b' };
    BEGIN $outer ~= 'c';
    $inner
}
is f() ~ f(), '77', 'what it stores in the variable is its value at each entry';
is $outer, '', 'the unit initializer still follows it';

my ($name, $hash);
{
    my $x will begin { $name = $_.VAR.name };
    my %h will begin { $_<a> = 1 };
    $hash = %h;
}
is $name, '$x', 'its topic is the variable';
is-deeply $hash, { a => 1 }, 'a hash it fills keeps what it stored';

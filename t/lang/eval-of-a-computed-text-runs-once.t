use Test;

# The program around an EVAL of computed text, in a scope that declares a
# routine: what follows the call ran twice, and then past the program's end.

plan 4;

my $begun;
sub with-begin { sub helper { 'helped' }; BEGIN $begun = ('help' ~ 'er()').EVAL }
is $begun, 'helped', 'a BEGIN reads the routine beside it';

my @log;
sub outer {
    sub helper { @log.push('helper'); 'helped' }
    my $got = ('help' ~ 'er()').EVAL;
    @log.push('after');
    $got
}
is outer(), 'helped', 'the value of the EVAL';
is @log.join(' '), 'helper after', 'what follows the EVAL runs once';

{
    sub inner { 'inner' }
    my @parts = ('inn' ~ 'er()').EVAL, 'next';
    is @parts.join(' '), 'inner next', 'the rest of a list follows the EVAL';
}

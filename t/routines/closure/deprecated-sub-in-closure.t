use Test;

# The report about a deprecated sub declared in a closure names the package it
# is in, once for all its calls (#24249).

plan 3;

my &run = -> $ {
    my sub old is DEPRECATED { 42 }
    old();
    old();
    Deprecation.report
};

my $report = run(1);
like $report, /'Saw 1 occurrence of deprecated code.'/, 'one occurrence';
like $report, /'Sub old (from GLOBAL) seen at:'/, 'the package is GLOBAL';
unlike $report, /'<closure>'/, 'no internal name';

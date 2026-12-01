use Test;

plan 2;

sub increment($x is rw) { $x++ }
sub through-eval(\value) { EVAL 'increment(value)' }

my $number = 1;
through-eval($number);
is $number, 2, 'an EVAL call writes through a caller sigilless parameter';

throws-like { through-eval(5) }, X::Parameter::RW,
    'an EVAL call refuses a value-bound sigilless parameter';


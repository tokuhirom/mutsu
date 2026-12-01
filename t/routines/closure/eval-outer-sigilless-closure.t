use Test;

plan 2;

sub increment($x is rw) { $x++ }

my \fixed = 5;
my &readonly = { EVAL 'increment(fixed)' };
throws-like { readonly() }, X::Parameter::RW,
    'EVAL in a closure refuses an outer readonly term';

my $number = 1;
my \alias = $number;
my &writable = { EVAL 'increment(alias)' };
writable();
is $number, 2, 'EVAL in a closure writes through an outer term container';


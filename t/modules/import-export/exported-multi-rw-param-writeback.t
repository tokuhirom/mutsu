use Test;
use lib 't/lib';
use ExportedMultiRwWriteback;

# An `is rw` parameter of a multi exported from a module writes the caller's
# variable on every call, also when the variable already holds what an
# earlier call assigned. String::Fields' `$foo.&apply-fields(...)` lost its
# second assignment (#19870).

plan 6;

my $foo = "x";
$foo.&apply-box(Box.new(:v(1)));
isa-ok $foo, Box, 'the first .& call writes the Str variable';
is $foo.v, 1, 'the first .& call stores the new object';

$foo.&apply-box(Box.new(:v(2)));
is $foo.v, 2, 'a second .& call writes the variable again';

apply-box($foo, Box.new(:v(3)));
is $foo.v, 3, 'a plain call writes the variable too';

my $sf := Box.new(:v(4));
my $bar = "y";
$bar.&apply-box($sf);
$bar.&apply-box(Box.new(:v(5)));
is $bar.v, 5, 'a caller variable named like the parameter does not matter';
is $sf.v, 4, 'the bound object the variable held is untouched';

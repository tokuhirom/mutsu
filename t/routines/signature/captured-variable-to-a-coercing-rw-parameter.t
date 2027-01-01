use v6;
use Test;

# #25979: a variable that a closure captured is converted for a parameter
# `Numeric(Str) $x is rw`.

plan 8;

sub typed(Numeric(Str) $x is rw) { $x }
sub plain(Numeric() $x is rw)    { $x }
sub raw(Numeric(Str) $x is raw)  { $x }
sub whole(Int(Str) $x is rw)     { $x }

my $digits = '01';
my &call = -> &to { to($digits) };
is-deeply typed($digits), 1, 'read by the mainline';
is-deeply call(&typed), 1, 'read by a closure';
is-deeply call(&plain), 1, 'without a source type';
is-deeply call(&raw), 1, 'is raw';
is-deeply call(&whole), 1, 'to Int';
is-deeply $digits, '01', 'the variable is left alone';

my $number = 5;
sub bump(Numeric(Str) $x is rw) { $x++ }
my &bumps = { bump($number) };
bumps();
is $number, 6, 'a variable that holds a number is bound itself';

class Row { }
multi sub infix:<==>(Row $a, Numeric(Str) $b is rw) is default { "rw $b" }
multi sub infix:<==>(Row $a, Numeric(Str) $b is readonly) is default { "ro $b" }
my &compare = -> $row { $row == $digits };
is compare(Row.new), 'rw 1', 'by an operator';

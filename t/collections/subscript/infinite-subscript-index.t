use Test;

# `NaN` and the infinities name no element.

plan 15;

my @a = 1, 2, 3;
my $inf = Inf;
throws-like { @a[$inf] }, X::Numeric::CannotConvert, 'a read';
throws-like { @a[NaN] }, X::Numeric::CannotConvert, 'a read at NaN';
throws-like { @a[-Inf] }, X::Numeric::CannotConvert, 'a read at -Inf';
throws-like { @a[0, Inf] }, X::Numeric::CannotConvert, 'a slice';
throws-like { (1, 2)[Inf] }, X::Numeric::CannotConvert, 'a List';
throws-like { (1..5)[Inf] }, X::Numeric::CannotConvert, 'a Range';
throws-like { 5[Inf] }, X::Numeric::CannotConvert, 'one item';
throws-like { @a[Inf]:exists }, X::Numeric::CannotConvert, ':exists';
throws-like { @a[Inf]:kv }, X::Numeric::CannotConvert, ':kv';
throws-like { @a[Inf]:p }, X::Numeric::CannotConvert, ':p';
throws-like { @a[Inf]:k }, X::Numeric::CannotConvert, ':k';
throws-like { @a[Inf]:v }, X::Numeric::CannotConvert, ':v';
throws-like { @a[Inf] = 5 }, X::Numeric::CannotConvert, 'a store';

is-deeply @a[1..Inf], (2, 3), 'a Range to Inf reads to the end';
is-deeply @a[1.7e0], 2, 'a finite Num is truncated';

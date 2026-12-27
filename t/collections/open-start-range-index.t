use Test;

# A Range that starts at `-Inf` has no first index.

plan 13;

my @a = ^5;
throws-like { @a[-Inf..2].elems }, X::Numeric::CannotConvert,
    message => 'Cannot convert -Inf to Int', 'read by -Inf..2';
throws-like { @a[*..2].elems }, X::Numeric::CannotConvert,
    message => 'Cannot convert -Inf to Int', 'read by *..2';
my $range = -Inf..2;
throws-like { @a[$range].elems }, X::Numeric::CannotConvert,
    message => 'Cannot convert Inf to Int', 'an itemized Range is its count';
throws-like { @a[*..2]:exists }, X::Numeric::CannotConvert, ':exists';
throws-like { @a[*..2] = 1, 2 }, X::Numeric::CannotConvert, 'a slice store';
is-deeply @a, [0, 1, 2, 3, 4], 'which stores nothing';
throws-like { (1, 2, 3)[-Inf..1].elems }, X::Numeric::CannotConvert, 'a List';
throws-like { (^5)[-Inf..1].elems }, X::Numeric::CannotConvert, 'a Range';
is-deeply @a[3..*].List, (3, 4), 'an open end still reads to the end';
is-deeply @a[3..Inf].List, (3, 4), 'also written Inf';

is -("1".."3"), -3, 'minus a Range of strings counts its elements';
{
    my $shifted = ("a".."c") - 1;
    isa-ok $shifted.min, Failure, 'an end that is no number shifts to a Failure';
    $shifted.min.so;
    isa-ok $shifted.max, Failure, 'at both ends';
    $shifted.max.so;
}

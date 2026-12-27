use v6;
use Test;

# An interpolation splits a word of `<<…>>`, and each part that looks like a
# number is an allomorph.

plan 7;

my $s = "x";
is-deeply <<$s-1 b>>, ("x", IntStr.new(-1, "-1"), "b"), 'after a scalar';
is-deeply <<5$s b>>, (IntStr.new(5, "5"), "x", "b"), 'before a scalar';
is-deeply <<6{$s}7>>, (IntStr.new(6, "6"), "x", IntStr.new(7, "7")), 'around a block';
is-deeply <<5-$s-6>>, ("5-", "x", IntStr.new(-6, "-6")), 'text that is no number stays a Str';
my @a = 1, 2;
is-deeply <<3@a[]4>>, (3, 1, 2, 4).map({ IntStr.new($_, ~$_) }).List, 'around an array';
is-deeply qqww{$s-1}, ("x", "-1"), 'qqww has no allomorphs';
is-deeply qqw{$s-1 2}, ("x-1", "2"), 'nor has qqw';

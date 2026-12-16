use Test;

# A `.wrap` on a built-in `elems` reached through `Array.^find_method` /
# `Hash.^find_method` runs for calls on `@`/`%` locals and on itemized
# aggregates, and `.restore` takes it off again (#22385).

plan 7;

my @w = 1, 2, 3;
my $h = Array.^find_method('elems').wrap(-> |c { 100 + callsame });
is @w.elems, 103, 'wrapped elems runs on an @ local';
my $x = @w;
is $x.elems, 103, 'wrapped elems runs on an itemized Array';
$h.restore;
is @w.elems, 3, 'restore takes the wrapper off for an @ local';
is $x.elems, 3, 'restore takes the wrapper off for an itemized Array';

my %h = a => 1, b => 2;
my $hw = Hash.^find_method('elems').wrap(-> |c { 200 + callsame });
is %h.elems, 202, 'wrapped elems runs on a % local';
my $y = %h;
is $y.elems, 202, 'wrapped elems runs on an itemized Hash';
$hw.restore;
is %h.elems, 2, 'restore takes the wrapper off for a % local';

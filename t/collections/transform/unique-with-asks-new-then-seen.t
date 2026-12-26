use v6;
use Test;

# `unique` and `repeated` ask `with($new, $seen)`, `squish` asks
# `with($previous, $new)`: a comparator need not be symmetric.

plan 14;

sub asked(&run) {
    my @asked;
    run(-> $a, $b { @asked.push("$a-$b"); False });
    @asked.join(' ')
}

is asked({ (1, 2, 3).unique(:with($_)).eager }), '2-1 3-1 3-2', '.unique';
is asked({ (1, 2, 3).repeated(:with($_)).eager }), '2-1 3-1 3-2', '.repeated';
is asked({ (1, 2, 3).squish(:with($_)).eager }), '1-2 2-3', '.squish';
is asked({ unique(1, 2, 3, :with($_)).eager }), '2-1 3-1 3-2', 'the sub unique';
is asked({ (1, 2, 3).unique(:as(* + 1), :with($_)).eager }), '3-2 4-2 4-3', 'with :as';

is (1, 2, 3).unique(:with(* %% *)), '1', 'multiples of a value seen are dropped';
my @a = 3, 1, 2;
is @a.unique(:with(* > *)), '3 1', 'an operator in WhateverCode';
is (3, 1, 2).unique(:with(&[<])), '3', 'a core operator';
is (1, 2, 3).repeated(:with(* %% *)), '2 3', '.repeated keeps them';

sub live($method) {
    asked -> &with {
        my $s = Supplier.new;
        $s.Supply."$method"(:&with).tap;
        $s.emit($_) for 1..3;
    }
}
is live('unique'), '2-1 3-1 3-2', '.unique of a live Supply';
is live('repeated'), '2-1 3-1 3-2', '.repeated of a live Supply';
is live('squish'), '1-2 2-3', '.squish of a live Supply';
is asked({ Supply.from-list(1, 2, 3).unique(:with($_)).tap }), '2-1 3-1 3-2',
    '.unique of a Supply from a list';
is asked({ Supply.from-list(1, 2, 3).squish(:with($_)).tap }), '1-2 2-3', '... and .squish';

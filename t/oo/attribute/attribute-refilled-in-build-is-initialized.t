use v6;
use Test;
use nqp;

# `@!a = @list` refills the attribute's Array in place. The attribute counts as
# initialized every time, not only the first time the statement runs (#24845).

plan 5;

class Rows {
    has @!rows is required;
    has $!n is required;
    submethod BUILD(:@rows!) { @!rows = @rows; $!n = @rows.elems }
    method zero { self.bless(rows => [[0], [0]]) }
    method n { $!n }
    method rows { @!rows }
}

lives-ok { Rows.zero for ^3 }, 'bless again and again with an `is required` array set in BUILD';
is-deeply (Rows.zero, Rows.zero).map(*.rows).List, ([[0], [0]], [[0], [0]]), 'each has its own rows';
is (^3).map({ Rows.zero.n }).join(','), '2,2,2', 'also in a map block';

class Unset {
    has @!rows is required;
    has $!n;
    submethod BUILD(:$set) { @!rows = 1, 2 if $set; $!n = 1 }
}
Unset.bless(:set) for ^3;
throws-like { Unset.bless(:!set) }, X::Attribute::Required, 'one BUILD leaves alone is still refused';

class Later {
    has @!a;
    method set(@l) { @!a = @l; Nil }
    method inited { nqp::attrinited(self, Later, '@!a') }
}
is-deeply (^3).map({ my $o = Later.new; $o.set([1]); ?$o.inited }).List, (True, True, True), 'nqp::attrinited after each store';

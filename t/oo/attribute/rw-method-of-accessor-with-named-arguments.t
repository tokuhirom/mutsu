use Test;

# PDF: an `is rw` method that ends in `self.AT-KEY('a', :check)`.

plan 6;

class H is Hash {
    method AT-KEY($key, :$check) is rw { my $val := callsame; $val }
    method acc is rw { self.AT-KEY('a', :!check) }
    method passed(:$check) is rw { self.AT-KEY('b', :$check) }
}
my $h = H.new;
$h.acc = 3;
is $h<a>, 3, 'a named argument behind the key';
$h.passed = 4;
is $h<b>, 4, 'a named argument passed on';
$h.AT-KEY('c', :!check) = 5;
is $h<c>, 5, 'the call written out';

class Own {
    has %.h;
    method AT-KEY($key, :$check) is rw { %!h{$key} }
    method acc is rw { self.AT-KEY('a', :!check) }
}
my $o = Own.new;
$o.acc = 6;
is $o<a>, 6, 'an AT-KEY of its own';

class L {
    has @.l;
    method AT-POS(|c) is rw { @!l.AT-POS(|c) }
    method m(|c) is rw { self.AT-POS(|c) }
}
my $l = L.new;
$l.m(0) = 7;
is $l[0], 7, 'a capture passed on';
$l.m(1) = 8;
is-deeply $l.l, [7, 8], 'and once more';

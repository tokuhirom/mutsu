use Test;

plan 8;

# `&!f($y)` with a callee that writes to its argument, called often enough for
# the method's body to be specialized.

class C {
    has &.f;
    method m() { my $y = 1; &!f($y); $y }
    method two() { my $x = 1; my $y = 2; my $z = 3; &!f($z); "$x$y$z" }
}
sub often(&code) { my $r; $r = code() for ^400; $r }
sub result(&f) { my $o = C.new(:&f); often({ $o.m }) }

is result({ $_ = 8 }), 8, 'a block that assigns $_';
is result({ $_++ }), 2, 'one that increments it';
is result({ inc($_) }), 2, 'one that hands it to an `is rw` parameter';
is result({ $_ + 1 }), 1, 'one that reads it';
is result(-> $v is rw { $v = 9 }), 9, 'an `is rw` parameter';
is result(&bump), 2, 'a multi with an `is rw` candidate';
is result(-> $v { $v }), 1, 'a plain parameter';
my $o = C.new(f => { $_ = 8 });
is often({ $o.two }), '128', 'the third of three variables';

sub inc($v is rw) { $v++ }
multi bump(Int $v is rw) { $v++ }
multi bump(Str $v) { $v }

use v6;
use Test;

# A bare block or a `try` body in a method stores into the elements of the
# invocant itself: `self<L> = 3` there turned `self` into a plain Hash (#24528).

plan 12;

class H is Hash {
    method block  { { self<L> = 3 }; self }
    method nested { { { self<L>++; self<Q><R> = 7 } }; self }
    method try-it { try { self<L> = 4 }; self }
    method slice  { { self<L M> = 5, 6 }; self }
}
sub fresh { my $h = H.new; $h<L> = 1; $h<M> = 2; $h }

given fresh() {
    my $got = .block;
    isa-ok $got, H, 'self is still the object';
    is .<L>, 3, 'the store reaches the object';
    is $got<M>, 2, 'the other elements are still there';
}
given fresh() {
    .nested;
    is .<L>, 2, 'an increment in a nested block';
    is .<Q><R>, 7, 'a nested store';
}
given fresh() {
    my $got = .try-it;
    isa-ok $got, H, 'self is still the object after a try';
    is .<L>, 4, 'a store in a try body';
}
given fresh() {
    .slice;
    is .<L M>, (5, 6), 'a slice store';
}

class A is Array { method m { { self[0] = 3; self[2] = 5 }; self } }
my $a = A.new(1, 2);
isa-ok $a.m, A, 'an is Array object keeps its class';
is $a, (3, 2, 5), '... and gets the elements';

class B is BagHash { method m { { self<L> = 3 }; self } }
my $b = B.new;
isa-ok $b.m, B, 'an is BagHash object keeps its class';
is $b<L>, 3, '... and gets the weight';

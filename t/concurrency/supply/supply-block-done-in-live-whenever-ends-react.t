use v6;
use Test;

# A `done` in a supply block's `whenever` over a live Supplier ends the block,
# and with it the react that taps it (#21767, FireFly's SSE stream).

plan 3;

my $end = Supplier.new;
my $body = supply { whenever $end.Supply { done } };
my $started = now;
Promise.in(0.3).then({ $end.emit(True) });
react { whenever $body { } }
ok now - $started < 10, 'the react ends when the block is done';

my $e2 = Supplier.new;
my $b2 = supply {
    whenever $e2.Supply { done }
    emit 'x';
};
my @got;
Promise.in(0.3).then({ $e2.emit(True) });
react { whenever $b2 { @got.push: $_ } }
is @got.join, 'x', 'what the block emitted before is delivered';

my $e3 = Supplier.new;
my $b3 = supply {
    whenever $e3.Supply { done }
    whenever Supply.from-list(<a b>) -> $v { emit $v }
};
my @got3;
Promise.in(0.3).then({ $e3.emit(True) });
react { whenever $b3 { @got3.push: $_ } }
is @got3.join(' '), 'a b', 'beside a replayed finite source';

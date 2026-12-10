use Test;

# A slice assignment through a class's own `is rw` AT-KEY assigns each
# element through its own accessor call, so a returned Proxy's STORE runs
# once per key (#20945; Cache::LRU).

plan 8;

class C {
    has %!e;
    has @.stored;
    multi method AT-KEY(::?CLASS:D: $key) is rw {
        my $s = self;
        Proxy.new(
            FETCH => method () { $s.get($key) },
            STORE => method ($v) { $s.set($key, $v) },
        );
    }
    method get($k) { %!e{$k} }
    method set($k, $v) { @!stored.push: $k; %!e{$k} = $v }
    multi method EXISTS-KEY(::?CLASS:D: $k) { %!e{$k}:exists }
}

my $c = C.new;
is-deeply ($c< a b c > = 1, 2, 3).List, (1, 2, 3), 'the slice assignment yields the values';
is-deeply $c.stored, [<a b c>], 'each key is STOREd once, in order';
is $c<a>, 1, 'the first element reads back';
ok $c<a>:exists, 'the element exists';
is ++$c<b>, 3, 'a stored element increments';

my @k = <m n>;
$c{@k} = 7, 8;
is-deeply $c<m n>.List, (7, 8), 'a slice through an array of keys';

class D {
    has %!e;
    multi method AT-KEY(::?CLASS:D: $k) is rw { %!e{$k} }
}
my $d = D.new;
$d<p q> = 4, 5, 6;
is $d<p>, 4, 'a plain rw element slot takes the first value';
is $d<q>, 5, 'and the second; the extra value is dropped';

use Test;

# Threads that store an element through an accessor while others delete, push
# or shift in the same attribute. Unsynchronized concurrent mutation has no
# defined answer in Raku, so this pins mutsu's guarantee, not a Raku one: every
# round finishes, with no panic and no corrupted heap.

plan 7;

class Held {
    has @.a is rw;
    has %.h is rw;
    has %!p;
    method apart is rw { %!p }
}

sub rounds(&one, &other) {
    for ^12 {
        my $held = Held.new(a => (1, 2, 5, 6), h => { a => 1, b => 2 });
        await (^4).map: -> $i {
            start { for ^300 -> $k { $i %% 2 ?? one($held, $k) !! other($held, $k) } }
        }
    }
    True
}

ok rounds(-> $o, $k { $o.h{"n$k"} = 1 }, -> $o, $k { $o.h{"n$k"}:delete }), 'a store and a delete of a hash element';
ok rounds(-> $o, $k { $o.h{"n$k"} = [1] }, -> $o, $k { $o.h{"n$k"}:delete }), 'the same with an array as the value';
ok rounds(-> $o, $k { $o.h{"n$k"}++ }, -> $o, $k { $o.h{"n$k"}:delete }), 'a step and a delete';
ok rounds(-> $o, $k { $o.apart{"n$k"} = 1 }, -> $o, $k { $o.apart{"n$k"}:delete }),
    'a store through a method named apart from its attribute';
ok rounds(-> $o, $k { $o.a[$k % 9] = $k }, -> $o, $k { $o.a.push($k); $o.a.shift }), 'a store beside push and shift';
ok rounds(-> $o, $k { $o.a.push($k) }, -> $o, $k { $o.a.shift }), 'push and shift';
ok rounds(-> $o, $k { $o.a[$k % 4]++ }, -> $o, $k { $o.a.shift }), 'a step beside shift';

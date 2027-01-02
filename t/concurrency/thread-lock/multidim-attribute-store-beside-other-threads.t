use Test;

# Stores at several dimensions of an attribute's container beside other threads
# that replace the container, delete from it or store below another key. A hash
# with an element that is no hash (`{1 => {2 => 1}}` seen from a store at
# `{3;4;5}`) used to be written without the lock. Every row ends with a store
# after the threads are done, which shows a damaged container.

plan 16;

class Held { has %.h is rw; has @.a is rw; has %.o{Int} is rw }
class Plain { }

sub together(&one, &other) {
    for ^3 {
        my $held = Held.new;
        await (^4).map: -> $t {
            start {
                for ^150 -> $i {
                    $t %% 2 ?? (try one($held, $i)) !! (try other($held, $i));
                }
            }
        };
        $held.h = (a => 1);
        $held.h{1;2} = 7;
        $held.a = ();
        $held.a[1;1] = 8;
        return 'damaged' unless $held.h.elems == 2 && $held.h{1}{2} == 7 && $held.a[1][1] == 8;
    }
    'ok'
}

is together({ $^o.h{1;2} = $^i; $o.h{3;4;5} = $i }, { $^o.h{1;2} = $^i; $o.h{3;4;5} = $i }), 'ok',
    'stores at two depths of one hash';
is together({ $^o.h{1;2} = $^i; $o.h{3;4;5} = $i }, { my $x = $^o.h{3;4;5}:exists; $^i }), 'ok',
    'beside :exists';
is together({ $^o.h{1;2} = $^i; $o.h{3;4;5} = $i }, { $^o.h{1;2}:delete; $^i }), 'ok',
    'beside :delete';
is together({ $^o.h<x y> = $^i, 1; $o.h{3;4;5} = $i }, { $^o.h{3;4}:delete; $^i }), 'ok',
    'beside plain values and a :delete of a row';
is together({ $^o.h{1;2} = $^i }, { $^o.h = (a => $^i) }), 'ok',
    'a hash that another thread replaces';
is together({ $^o.a[1;2] = $^i }, { $^o.a = (1, $^i) }), 'ok',
    'an array that another thread replaces';
is together({ $^o.h<z> = 1.5; $o.h{1.5;$^i % 9} = $i }, { $^o.h{1.5;$^i % 7} = $i }), 'ok',
    'a fraction as the key beside a fraction as an element';
is together({ $^o.h<z> = Plain.new; $o.h{1e0;$^i % 9} = $i }, { $^o.h{True;$^i % 7} = $i }), 'ok',
    'other numbers as the key beside an object';
is together({ $^o.h<y> = {}; $o.h{*;$^i % 9} = $i }, { $^o.h<z> = Plain.new; $o.h{"y";$^i % 7} = $i }), 'ok',
    'all elements, an object among them';
is together({ $^o.o{$^i % 4;$i % 9} = $i }, { $^o.o{$^i % 4;$i % 7} = $i }), 'ok',
    'a hash with typed keys';

# No lock is held while a method of the program runs.
class Waits {
    has %!h; has @!a; has %!deep;
    method h is rw { await start { %!h<x>:delete }; %!h }
    method a is rw { await start { @!a.push(1) }; @!a }
    method deep is rw { await start { %!deep<x>:delete }; %!deep }
    method all { %!h, @!a, %!deep }
}

my $waits = Waits.new;
$waits.h<a> = 1;
$waits.a[1] = 3;
$waits.deep{1;2} = 4;
my ($h, $a, $deep) = $waits.all;
is-deeply $h, {a => 1}, 'an element store through a method that awaits a thread';
is-deeply $a, [1, 3], 'the same for an array';
is $deep.raku, '${"1" => ${"2" => 4}}', 'the same at two dimensions';
is $waits.h<a>, 1, 'and a read';

# What a store below a plain value answers does not change beside a thread.
my $held = Held.new;
$held.h<a> = 5;
dies-ok { $held.h{'a';'b'} = 1 }, 'a store below a whole number dies';
is $held.h<a>, 5, 'and leaves it alone';

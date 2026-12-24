use v6;
use Test;

# `:exists` reads the length of the array before it answers. While other threads
# push, pop, shift and splice the same array, that must neither panic nor corrupt
# the heap (#23599). Unsynchronized concurrent mutation has no defined answer in
# Raku, so this pins mutsu's guarantee, not a Raku one.

my @families =
    'one index'   => -> @x { @x[3]:exists },
    'from the end' => -> @x { @x[*-1]:exists },
    'slice'       => -> @x { (@x[1, 2, 3]:exists).elems },
    'mixed slice' => -> @x { (@x[0, *-1, 1..2]:exists).elems },
    'open range'  => -> @x { (@x[1..*]:exists).elems },
    'whatever'    => -> @x { (@x[*]:exists).elems },
    'with :kv'    => -> @x { (@x[1, 2]:exists:kv).elems },
;

plan @families.elems;

sub drive(&read) {
    for ^4 {
        my @x = ^20;
        await (^4).map: -> $i {
            start {
                for ^150 -> $k {
                    given $i {
                        when 0 { @x.unshift($k); @x.shift }
                        when 1 { @x.append($k, $k); @x.splice(0, 2) }
                        default { read(@x) }
                    }
                }
            }
        }
    }
    True
}

for @families -> $family {
    ok drive($family.value), $family.key;
}

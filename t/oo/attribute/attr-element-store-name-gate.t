use Test;

# An element store asks, per execution, whether its target names an attribute
# (`@!a`, `@.a`, `%!h`, `$!h<k>`) whose cell it must refresh and write back,
# and the shared-side store resolves a captured `@a` by its pre-interned name
# (#19406). Every attribute form must still reach the instance, a same-named
# lexical must stay a lexical, and stores into a captured array from several
# threads must all land.

plan 9;

class Box {
    has @!priv;
    has @.pub;
    has %!h;
    has $!sh = {};
    method fill() {
        for ^5 -> $i {
            @!priv[$i] = $i * 2;
            @.pub[$i] = $i * 3;
            %!h{"k$i"} = $i;
            $!sh<x> = $i;
        }
        self
    }
    method priv() { @!priv.join(',') }
    method h() { %!h.sort.map(*.kv.join('=')).join(',') }
    method sh() { $!sh<x> }
    method closure-store() {
        my &f = -> $i { @!priv[$i] = 'c' };
        f($_) for ^2;
        @!priv.join(',')
    }
}

my $b = Box.new.fill;
is $b.priv, '0,2,4,6,8', 'a private array attribute element store';
is $b.pub.join(','), '0,3,6,9,12', 'a public array attribute element store';
is $b.h, 'k0=0,k1=1,k2=2,k3=3,k4=4', 'a private hash attribute element store';
is $b.sh, 4, 'a scalar attribute holding a hash';
is $b.closure-store, 'c,c,4,6,8', 'an attribute element store from a closure';

{
    my @priv = 0 xx 3;
    for ^3 -> $i { @priv[$i] = $i + 10 }
    is @priv.join(','), '10,11,12', 'a lexical array is not taken for an attribute';
}

{
    our @pkg = 0 xx 3;
    for ^3 -> $i { @pkg[$i] = $i * 5 }
    is @OUR::pkg.join(','), '0,5,10', 'a package array element store';
}

{
    my @backing = 0 xx 64;
    my @slots := @backing;
    my @writers = (^4).map: -> $t {
        start {
            for ^2000 -> $i { @slots[$t * 16 + ($i +& 15)] = $t * 1000 + $i }
            1
        }
    };
    await @writers;
    is ([+] @slots), 223456, 'disjoint stores into a captured array from four threads';
    is @slots[16], 2984, 'the last store of a worker is visible after await';
}

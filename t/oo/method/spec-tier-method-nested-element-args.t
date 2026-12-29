use Test;

# An element argument of a call through a code value, in a method hot enough
# for a compiled body. `$f(%h<a>[$i])` asks first whether the callee binds the
# element's container; a callee that takes plain values keeps the body running,
# any other callee writes through as ever.

plan 12;

class T {
    has @.f;
    method bounds() { %(lo => [1, 2, 3], hi => [10, 20, 30]) }
    method nested(@p) {
        my %b = self.bounds;
        my $r = 0;
        for ^@p.elems -> $i {
            $r += self.f[0](@p[$i], %b<lo>[$i], %b<hi>[$i]);
        }
        $r ~ ' ' ~ %b<lo>.join(',') ~ ' ' ~ %b<hi>.join(',')
    }
    method one() {
        my %b = lo => [1, 2, 3];
        my $r = self.f[0](%b<lo>[1]);
        $r ~ ' ' ~ %b<lo>.join(',')
    }
    method flat() {
        my @x = 1, 2, 3;
        my $r = self.f[0](@x[1]);
        $r ~ ' ' ~ @x.join(',')
    }
    method missing() {
        my %b = lo => [1, 2, 3];
        my $r = self.f[0](%b<no>[1]);
        $r ~ ' ' ~ %b.keys.join(',')
    }
}

sub hot(&code) {
    my $last;
    $last = code() for ^300;
    $last
}

my $t = T.new(f => [-> $p, $lo, $hi { $p * ($hi - $lo) }]);
is hot({ $t.nested([1, 2, 3]) }), '126 1,2,3 10,20,30', 'three arguments, two of them nested elements';

$t = T.new(f => [-> $p, $lo is rw, $hi { $lo = 0; $hi }]);
is hot({ $t.nested([1, 2, 3]) }), '60 0,0,0 10,20,30', 'an `is rw` parameter writes the nested element';

$t = T.new(f => [-> $p, $lo, $hi is raw { $hi = 5; $p }]);
is hot({ $t.nested([1, 2, 3]) }), '6 1,2,3 5,5,5', 'an `is raw` parameter writes the nested element';

$t = T.new(f => [-> $x { $x + 1 }]);
is hot({ $t.one }), '3 1,2,3', 'one nested element';
is hot({ $t.flat }), '3 1,2,3', 'one plain element';


$t = T.new(f => [-> $x { $x // 'none' }]);
is hot({ $t.missing }), 'none lo', 'a missing row is not created';

$t = T.new(f => [{ $_ + 1 }]);
is hot({ $t.one }), '3 1,2,3', 'a block that reads its topic, nested element';
is hot({ $t.flat }), '3 1,2,3', 'a block that reads its topic, plain element';

$t = T.new(f => [{ $_ = 9 }]);
is hot({ $t.one }), '9 1,9,3', 'a block that writes its topic, nested element';
is hot({ $t.flat }), '9 1,9,3', 'a block that writes its topic, plain element';

# The callee changes after the body was compiled for another one.
$t = T.new(f => [-> $x { $x + 1 }]);
hot({ $t.one });
hot({ $t.flat });
$t.f[0] = -> $x is rw { $x = 7 };
is $t.one, '7 1,7,3', 'a later callee that writes, nested element';
is $t.flat, '7 1,7,3', 'a later callee that writes, plain element';

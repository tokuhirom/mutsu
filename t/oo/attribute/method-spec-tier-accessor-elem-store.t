use Test;

# Compiled bodies of the specializing tier (ADR-22739) that store a hash
# element through a generated accessor (`$r.children{$k} = $v`). Each method
# is called past the settle point (in sink position, where the tier is
# entered); the results must be those of the method's frame, also when a
# frame continues the body part-way (MUTSU_SPEC_STRESS=1).

plan 10;

my constant N = 1500;

role R { has R %.children; has $.n = 0 }
class T does R {
    has $.c = 0;
    method put($r, $k, $v) { $r.children{$k} = $v; 1 }
    method own($k) { $!c = $!c + 1; self.children{$k} = self; $!c = $!c + 1; self }
}

my $t = T.new;
my $s = T.new;
$t.put($s, "k$_", T.new(n => $_)) for ^N;
is $s.children.elems, N, 'every element is stored';
is ([+] $s.children.values.map(*.n)), [+](^N), 'each element holds its value';

my $o = T.new;
$o.own("k$_") for ^N;
is $o.c, N * 2, 'stores around the element store are kept';
ok $o.children<k7> === $o, 'the receiver itself is stored';

class U { has Int %.h; method put($r, $k, $v) { $r.h{$k} = $v; 1 } }
my $u = U.new;
$u.put($u, "a$_", $_) for ^N;
throws-like { $u.put($u, 'z', 'str') }, X::TypeCheck::Assignment,
    'a value of the wrong type still dies';

# The shapes of a trie merge's loop: `.keys` of an accessor's Hash, an
# element passed to a method, `.push` of `{$k}:p`, an element store.
class Nd {
    has Nd %.children;
    has $.v = 0;
    method pick(Nd $a, Nd $b) { $a.v >= $b.v ?? $a !! $b }
    method join(Nd $r, Nd $s) {
        for $s.children.keys -> $k {
            if $r.children{$k}:!exists {
                $r.children.push: $s.children{$k}:p;
            } else {
                $r.children{$k} = self.pick($s.children{$k}, $r.children{$k});
            }
        }
        1
    }
}
my $j = Nd.new;
my $r = Nd.new;
my $s2 = Nd.new;
$s2.children{"k$_"} = Nd.new(v => $_) for ^20;
$j.join($r, $s2) for ^N;
is $r.children.elems, 20, 'pushed pairs add their keys';
is ([+] $r.children.values.map(*.v)), [+](^20), 'the merged elements keep their values';
my $big = Nd.new;
$big.children{"k$_"} = Nd.new(v => 100 + $_) for ^10;
$j.join($r, $big) for ^N;
is $r.children.elems, 20, 'existing keys are replaced, not added';
is ([+] $r.children.values.map(*.v)), [+](|(100..109), |(10..19)), 'the larger element wins';
is ($r.children.keys.sort.head(3)).join(','), 'k0,k1,k10', 'the keys stay as written';

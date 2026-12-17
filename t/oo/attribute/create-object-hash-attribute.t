use Test;

# An instance allocated with `.CREATE` gets the same `@`/`%` attribute
# containers `.new` gives it: an object hash for `has %!h{Mu}`, a typed hash
# for `has Int %.h` (#22441, Algorithm::Dijkstra's `self.CREATE.add-edges`).

plan 5;

class G {
    has %!adj{Mu};
    method add($k) { %!adj{$k} = 1; self }
    method has($k) { %!adj{$k}:exists }
    method keys { %!adj.keys }
}

my $g = G.CREATE.add(20);
ok $g.has(20), 'the Int key is found';
nok $g.has('20'), 'a Str key does not find the Int key';
ok $g.keys[0] ~~ Int, 'the key keeps its type';

class T { has Int %.h }
my $t = T.CREATE;
throws-like { $t.h<a> = 'x' }, X::TypeCheck::Assignment,
    'a typed hash attribute keeps its value type';

class P { has %.h }
my $p = P.CREATE;
$p.h<a> = 1;
is P.CREATE.h.elems, 0, 'each instance gets its own hash';

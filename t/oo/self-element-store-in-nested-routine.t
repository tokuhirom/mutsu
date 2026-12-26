use Test;

# `self<k> = v` in a sub, block or thread nested in a method of a class that is
# a Hash or an Array stores into the invocant.
plan 11;

class H is Hash {
    method plain  { sub f { self<L> = 3 }; f(); self }
    method orelse { sub f { self<L> //= 3; 2 }; f(); f(); self }
    method add    { sub f { self<L> += 3 }; f(); f(); self }
    method slice  { sub f { self<a b> = 3, 4 }; f(); self }
    method deep   { sub f { sub g { self<L> = 5 }; g() }; f(); self }
    method block  { my &c = { self{$_} = 6 }; c('L'); c('M'); self }
    method bound  { sub f { self<L> := 7 }; f(); self }
    method thread { await start { self<L> = 8 }; self }
}
is H.new.plain<L>, 3, 'assignment in a sub';
is H.new.orelse<L>, 3, '//= in a sub';
is H.new.add<L>, 6, '+= in a sub';
is H.new.slice<a b>.join(','), '3,4', 'a slice';
is H.new.deep<L>, 5, 'a sub in a sub';
is H.new.block<L M>.join(','), '6,6', 'a closure';
is H.new.bound<L>, 7, 'binding';
is H.new.thread<L>, 8, 'a thread';

class V is Array {
    method fill { sub f { self[1] = 3; self[0] //= 5; self[1] += 2; self[0]++ }; f(); self }
}
is V.new.fill.join(','), '6,5', 'an Array';

class Keyed does Associative {
    has %.h handles <AT-KEY EXISTS-KEY>;
    method ASSIGN-KEY($k, $v) { %!h{$k} = $v + 1 }
    method fill { sub f { self<L> = 3 }; f(); self }
}
is Keyed.new.fill<L>, 4, "a class's own ASSIGN-KEY";

role Fills { method fill { sub f { self<L> = 9 }; f(); self } }
class FilledHash is Hash does Fills { }
is FilledHash.new.fill<L>, 9, 'in a method of a role';

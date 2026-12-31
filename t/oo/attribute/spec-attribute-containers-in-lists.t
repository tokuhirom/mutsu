use Test;

# A method that puts `$!x` in a list or a Pair hands out the attribute's own
# container, also once its body is compiled (`MUTSU_SPEC_TIER`), so each case
# runs often enough for that.

plan 24;

class C {
    has $!w = 1;
    has Int $!i = 2;
    has $!d is default(7) = 3;
    has $!u;
    has @!a = 1, 2;
    has $!s = [4, 5];
    has $!z = slip(8, 9);
    method w { $!w }
    method i { $!i }
    method d { $!d }
    method u { $!u }
    method s { $!s }
    method list { ($!w, $!i) }
    method back { return ($!w, 9) }
    method pair { a => $!w }
    method keyed { my $k = 'key'; $k => $!i }
    method pairs { (a => $!w, b => $!i) }
    method default { ($!d, 1) }
    method unset { ($!u, 1) }
    method item { ($!s, 1) }
    method slipped { ($!z, 1) }
    method twice { ($!w, $!w) }
    method store($n) { my $l = ($!w, 1); $!w = $n; $l[0] }
    method after($n) { $!w = $n; ($!w, 0) }
    method other($l, $n) { $!w = $n; $l[0] }
    method name { ($!w, 1)[0].VAR.name }
    method bind($v) { $!w := $v; self }
}

# The answers of `$n` calls that are not right.
sub wrong(&right, $n = 400) { (^$n).grep({ !right($_) }).elems }

my $o = C.new;
is wrong({ $o.list eqv (1, 2) }), 0, 'a list of two attributes';
is wrong({ $o.list[0] = $_; $o.w == $_ }), 0, 'a store into the list reaches the attribute';
is wrong({ $o.back[0] = $_; $o.w == $_ }), 0, 'a returned list';
is wrong({ C.new.list eqv (1, 2) }), 0, 'a fresh object each time';
is wrong({ my $n = C.new; $n.list[0] = $_; $n.w == $_ }), 0, 'a store into a fresh object';
is wrong({ my $n = C.new; my $l = $n.list; $n.after($_); $l[0] == $_ }), 0,
    'a store into the attribute shows in the list';
is wrong({ $o.pair.value = $_; $o.w == $_ && $o.pair.key eq 'a' }), 0, 'a Pair';
is wrong({ $o.keyed.value = $_; $o.i == $_ && $o.keyed.key eq 'key' }), 0, 'a Pair with a variable key';
is wrong({ $o.pairs[1].value = $_; $o.i == $_ && $o.pairs.elems == 2 }), 0, 'a list of Pairs';
is wrong({ C.new.pairs.raku eq '(:a(1), :b(2))' }), 0, 'Pairs of a fresh object';

is wrong({ try { $o.list[1] = 'x' }; $! ~~ X::TypeCheck::Assignment && $o.i ~~ Int }), 0,
    'the type of the attribute refuses a value';
is wrong({ my $n = C.new; try { $n.list[1] = 'x' }; $! ~~ X::TypeCheck::Assignment }), 0,
    'also on a fresh object';
is wrong({ my $n = C.new; $n.default[0] = Nil; $n.d == 7 }), 0, 'Nil resets to the default';
is wrong({ my $n = C.new; $n.unset[0] = $_; $n.u == $_ }), 0, 'an attribute with no value yet';
is wrong({ my $n = C.new; $n.item.elems == 2 && $n.item[0].elems == 2 }), 0, 'an array in a `$` attribute is one item';
is wrong({ my $n = C.new; $n.item[0] = $_; $n.s == $_ }), 0, 'and can be replaced';
is wrong({ $o.slipped eqv (8, 9, 1) }), 0, 'a Slip is spliced';
is wrong({ my $n = C.new; $n.twice[0] = $_; $n.twice[1] == $_ }), 0, 'the attribute twice';

is wrong({ $o.store($_) == $_ }), 0, 'a store after the list was made';
is wrong({ $o.after($_)[0] == $_ }), 0, 'a store before the list is made';
{
    my $l = $o.list;
    is wrong({ $o.other($l, $_) == $_ }), 0, 'a method that stores, then reads a list made before';
}
is wrong({ $o.name eq '$!w' }), 0, 'the container has the name of the attribute';
is wrong({ my $n = C.new.bind(42); $n.list[0] == 42 && !(try { $n.list[0] = 1; True }) }), 0,
    'an attribute bound to a value has no container';

class D is C { has $!w = 'own'; method mine { ($!w, 1) } }
is wrong({ my $n = D.new; $n.mine[0] = $_; $n.w == 1 && $n.list[0] == 1 && $n.mine[0] == $_ }), 0,
    'private attributes of the same name in a parent and a child';

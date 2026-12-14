use Test;

# An element store or step on a private aggregate attribute (`%!h{$k} = v`,
# `@!a[$i] = v`, `%!h{$k}++`, `--@!a[$i]`) goes through the attribute's slot
# and lands in the container the instance holds (ADR-18356 D2). Each case
# keeps rakudo's answer across calls, instances, closures, threads and a
# container replaced in between.

plan 22;

class H {
    has %!h;
    has @!a;
    method set($k, $v) { %!h{$k} = $v }
    method inc($k) { %!h{$k}++ }
    method pre($k) { ++%!h{$k} }
    method dec($k) { %!h{$k}-- }
    method aset($i, $v) { @!a[$i] = $v }
    method ainc($i) { @!a[$i]++ }
    method apre($i) { --@!a[$i] }
    method hh { %!h }
    method aa { @!a }
    method reset { %!h = (); @!a = () }
    method via-closure($k) { my &f = { %!h{$k} = "c" }; f(); %!h{$k} }
    method nested($k) { self.set($k, 1); %!h{$k} = %!h{$k} + 10 }
}

my $o = H.new;
$o.set("a", 1) for ^3;
is-deeply $o.hh, { a => 1 }, 'a store lands in the instance\'s hash';
is (^3).map({ $o.inc("n") }).join(","), "0,1,2", 'postfix ++ returns the old value, repeatedly';
is $o.pre("n"), 4, 'prefix ++ returns the new value';
is $o.dec("n"), 4, 'postfix -- returns the old value';
is $o.hh<n>, 3, 'the steps landed in the instance\'s hash';

$o.aset(2, "x");
is $o.aa.elems, 3, 'an array element store extends the array';
is $o.aa[2], "x", 'the stored array element reads back';
$o.ainc(0) for ^2;
is $o.apre(0), 1, 'array element steps';

my $p = H.new;
$p.set("a", 9);
is $o.hh<a> ~ "," ~ $p.hh<a>, "1,9", 'each instance keeps its own hash';

$o.reset;
$o.set("z", 5);
is-deeply $o.hh, { z => 5 }, 'a store after the hash was replaced lands in the new hash';

my %held := $o.hh;
$o.set("y", 6);
is %held<y>, 6, 'a holder of the attribute\'s hash sees the store';

is $o.via-closure("q"), "c", 'a store from a closure inside the method';
is $o.nested("m"), 11, 'a store after a nested call that stored into the same hash';

my $t = H.new;
await (^4).map: -> $n { start { $t.set("k$n", $n) for ^50 } };
is $t.hh.elems, 4, 'stores from several threads land in the one hash';

class Sub is H { method more($k) { self.set($k, "s"); self.hh{$k} } }
is Sub.new.more("w"), "s", 'an inherited method stores into a subclass instance\'s hash';

# A typed or defaulted attribute keeps its element rules.
class T {
    has Int %!t;
    has %!d is default(5);
    has Int @!ia;
    method tset($k, $v) { %!t{$k} = $v }
    method tinc($k) { %!t{$k}++ }
    method dget($k) { %!d{$k} }
    method dinc($k) { %!d{$k}++ }
    method iaset($i, $v) { @!ia[$i] = $v }
    method ia { @!ia }
}
my $ty = T.new;
dies-ok { $ty.tset("a", "x") }, 'a typed attribute hash refuses a wrong-typed element';
$ty.tset("a", 2);
is $ty.tinc("a"), 2, 'a typed attribute hash steps';
is $ty.dget("z"), 5, 'is default answers an absent element';
is $ty.dinc("z"), 5, 'a step on a defaulted attribute hash starts from the default';
is $ty.dget("z"), 6, 'and lands';
dies-ok { $ty.iaset(0, "x") }, 'a typed attribute array refuses a wrong-typed element';
$ty.iaset(1, 3);
is $ty.ia[1], 3, 'a typed attribute array stores';

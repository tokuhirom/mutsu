use Test;

# A compiled (specialized) leaf body runs straight from the call site,
# and a sunk plain object sinks to nothing unless it has a sink of its own.

plan 8;

class T {
    has $.key = "";
    has Int $.n = 0;
    method setKey($k) { $!key = $k; self }
    method setN($v) { $!n = $v; self }
}

my $t = T.new;
for ^3000 { $t.setKey("k$_") }
is $t.key, "k2999", 'setter called from a loop stores every time';

my $r;
for ^3000 { $r = $t.setKey("a") }
ok $r === $t, 'setter returns the very receiver';

my $ok = True;
for ^3000 { $t.setN($_); $ok = False unless $t.n == $_ }
ok $ok, 'each store is seen by the next read';

dies-ok { $t.setN("x") }, 'typed attribute still refuses a Str after specialization';
is $t.n, 2999, 'a refused store leaves the attribute as it was';

my $sunk = 0;
class S { method sink { $sunk++ } }
for ^5 { S.new }
is $sunk, 5, 'a class with its own sink still runs it when sunk';

class Plain { has $.x }
for ^5 { Plain.new(x => 1) }
pass 'sinking a plain object does nothing';

sub f { fail "boom" }
dies-ok { f(); 1 }, 'sinking an unhandled Failure still throws';


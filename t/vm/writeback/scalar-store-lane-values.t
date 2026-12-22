use Test; plan 13;
class N { has $.v; has $.w; has UInt:D $!n = 0; has Int:D $.d = 1;
  method set($x) { $!v = $x; self }; method d-set($x) { $!d = $x; self } }
my $n = N.new; $n.set($_) for ^300; is $n.v, 299, 'an untyped attribute beside a `:D` one';
$n.set("s"); is $n.v, 's', '... takes any type'; $n.set(Nil); ok $n.v === Any, '... and Nil resets it';
throws-like { $n.d-set("x") }, X::TypeCheck::Assignment, 'the `:D` attribute still checks its type';
throws-like { $n.d-set(Int) }, Exception, '... and its smiley'; is $n.d, 1, '... and keeps its value';
class M is N { has Str $.v2 }; my $m = M.new; $m.set($_) for ^300; is $m.v, 299, 'the same through a subclass';
sub cp($p is copy, $q) { $p = $q; $p }
is (cp(1, $_) for ^300).tail, 299, 'an `is copy` parameter';
is cp(1, "x"), 'x', '... takes any type'; is cp(1, 1/3), 1/3, '... a Rat';
sub mu($p is copy) { $p = Mu }; throws-like { mu(1) }, X::TypeCheck::Assignment, '... but not Mu';
sub cap($p is copy) { my $c = { $p = $p + 1 }; $c() for ^300; $p.VAR.of.^name ~ $p }
is cap(0), 'Any300', 'an `is copy` parameter a closure stores into';
class T { method m(:$j is copy) { $j = $j * 2 for ^2; $j } }
is (T.m(j => $_) for ^300).tail, 1196, 'a named `is copy` parameter';

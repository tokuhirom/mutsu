use Test;

# `.item`, `.self`, `.so` and `.not` of a user class's objects and type
# objects, each asked more than once at one site.
class P { has $.v }
class T { has $.v; method Bool { ?$!v } }
class D { has $.v; method defined { $!v > 0 } }
class S { method so { "own so" }; method not { "own not" }; method item { "own item" }; method self { "own self" } }
class TT is T { }
class L is Array { }
class H is Hash { }
class I is Int { }
class St is Str { }
role R { method Bool { False } }
class C does R { }
class F { method FALLBACK($n) { "fb-$n" } }
class E is Exception { }

sub ask($o) { ($o.so, $o.not, $o.item =:= $o || $o.item === $o, $o.self === $o).join(" ") }

for ^3 {
    is ask(P.new(v => 1)), "True False True True", 'an instance';
    is ask(P), "False True True True", 'a type object';
}
is ask(T.new(v => 1)), "True False True True", 'a user Bool that is true';
is ask(T.new(v => 0)), "False True True True", 'and false at the same site';
is ask(T.new(v => 3)), "True False True True", 'and true again';
is ask(TT.new(v => 0)), "False True True True", 'an inherited Bool';
is D.new(v => 0).so, False, 'a user defined that is false';
is ask(C.new), "False True True True", 'a Bool from a role';
is ask(F.new), "True False True True", 'FALLBACK is not asked';
is ask(E.new), "True False True True", 'an exception object';
is ask(St.new(value => "")), "False True True True", 'an empty Str subclass';
is ask(St.new(value => "a")), "True False True True", 'a Str subclass';

sub late($o) { $o.so }
sub own($o) { ($o.so, $o.not, $o.item, $o.self).join(",") }
is own(S.new), "own so,own not,own item,own self", 'methods the class declares';
is own(P.new).split(",")[0, 1].join(","), "True,False", 'another class at that site';
is own(S.new), "own so,own not,own item,own self", 'and the first again';

sub truth($o) { ($o.so, $o.not).join(" ") }
my $l = L.new;
is truth($l), "False True", 'an empty Array subclass';
$l.push(1);
is truth($l), "True False", 'and one with an element';
my $h = H.new;
is truth($h), "False True", 'an empty Hash subclass';
$h<a> = 1;
is truth($h), "True False", 'and one with a pair';
is truth(I.new(0)), "False True", 'a zero Int subclass';
is truth(I.new(4)), "True False", 'and four';
is truth(P.new but False), "False True", 'an object mixed with False';
is truth(P.new but role { method Bool { False } }), "False True", 'an object with a mixed-in Bool';
is truth(P.new), "True False", 'a plain object after them';
is truth(sub { }), "True False", 'a sub';
is truth(any(P.new, P)), "True False", 'a Junction';
{
    my $f = Failure.new("x");
    is truth($f), "False True", 'a Failure';
    ok $f.handled, 'which is handled by the question';
}
is truth(run($*EXECUTABLE, '-e', 'exit 1')), "False True", 'a Proc that failed';
is truth(run($*EXECUTABLE, '-e', 'exit 0')), "True False", 'and one that did not';

{
    my $p = P.new(v => 7);
    $p.item.v;
    is $p.self.v, 7, '.self is the object';
    my @a = $p.item, 1;
    is @a.elems, 2, '.item in a list';
    $_ = $p;
    is (.so, .not).join(" "), "True False", 'on the topic';
    is P.new.so, True, 'on an expression';
    is $p.self.so.not, False, 'chained';
}

class Added { }
is late(Added.new), True, 'before ^add_method';
Added.^add_method('Bool', method { False });
Added.^compose;
is late(Added.new), False, 'after ^add_method';

# Each class at call sites of its own, so that its first call decides there.
class Ra is Rat { }
class Nu is Num { }
class I2 is I { }
{
    sub so-i($x)  { $x.so }
    sub not-i($x) { $x.not }
    is (so-i(I.new(0)) for ^3), "False False False", 'so of an Int subclass zero';
    is (not-i(I.new(0)) for ^3), "True True True", 'not of an Int subclass zero';
    is so-i(I.new(3)), True, 'and of a non-zero one at the same site';
}
{
    sub so-i($x) { $x.so }
    is (so-i(I2.new(0)) for ^3), "False False False", 'a subclass of an Int subclass';
}
{
    sub so-r($x) { $x.so }
    is (so-r(Ra.new(0, 1)) for ^3), "False False False", 'a Rat subclass zero';
}
{
    sub so-n($x) { $x.so }
    is (so-n(Nu.new(0e0)) for ^3), "False False False", 'a Num subclass zero';
}
{
    sub so-s($x) { $x.so }
    is (so-s(St.new(value => '')) for ^3), "False False False", 'an empty Str subclass';
}
{
    sub item-i($x) { $x.item }
    sub self-i($x) { $x.self }
    is (item-i(I.new(0)).^name for ^3), "I I I", 'item keeps the object';
    is (self-i(I.new(0)).^name for ^3), "I I I", 'self keeps the object';
}

done-testing;

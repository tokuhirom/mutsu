use v6;
use Test;

# More rows of rakudo's own tests (#25072).

plan 55;

throws-like '1 [&&] 2 :foo', X::Syntax::Adverb, what => '&infix:<&&>', 'no adverb on [&&]';
throws-like '1 [<] 2 :foo', X::Syntax::Adverb, what => '&infix:«<»', 'no adverb on [<]';

{
    subset Even of UInt where * %% 2;
    throws-like { Even(-3) }, X::Coerce::Impossible,
        message => /"from 'Int' into 'Even'" .* 'method Int returned an instance of Int'/,
        'a subset of UInt coerces to Int';
    throws-like { Even("57") }, X::Coerce::Impossible, message => /'method Int returned'/,
        'a string too';
    my sub w(Even() $x) { $x }
    throws-like { w(-3) }, X::Coerce::Impossible, message => /"into 'Even'"/,
        'a coercing parameter names the subset';
    is w("4"), 4, 'a value that fits is coerced';
}

{
    my @s;
    for 1..3 { FIRST my \t = 5; @s.push: t }
    is-deeply @s.map(*.defined).List, (True, False, False), 'a term of FIRST is set in the first turn';
}

{
    my class Bound { has Int $.v is built(:bind) }
    throws-like { Bound.new(v => 'nope') }, X::TypeCheck::Binding, 'built(:bind) binds';
    is Bound.new(v => 3).v, 3, 'and takes a value of the type';
}

{
    my role R[::T] { method w(T:D $v) { $v + 1 } }
    my class C does R[int] { }
    throws-like { C.new.w(Int) }, X::Parameter::InvalidConcreteness,
        'a native role argument is its boxed type in a signature';
    is C.new.w(4), 5, 'which takes a value';
}

# Which condition makes a loop a lazy one.
sub laziness($code) { EVAL "my \$i = 0; my \$s = do $code \{ last if \$i++ > 2; \$i }; \$s.is-lazy" }
is laziness('while 1'), True, 'while 1 is lazy';
is laziness('while True'), True, 'while True is lazy';
is laziness('until 0'), True, 'until 0 is lazy';
is laziness('while 1 + 0'), False, 'while 1 + 0 is not';
is laziness('until !1'), False, 'nor is until !1';
is laziness('loop (; 1 + 0;)'), False, 'nor is a loop with such a condition';

{
    my role R[@a ($x, $y)] { has $.z = $x; method v { "$x|$y" } }
    my class C does R[[7, 9]] { }
    is C.new.v, '7|9', 'a role parameter unpacks its argument';
    is C.new.z, 7, 'for an attribute default';
    is (5 but R[[1, 2]]).v, '1|2', 'in a mixin';
    my role N[:@a! ($x, $y)] { method v { "$x|$y" } }
    my class D does N[:a([7, 9])] { }
    is D.new.v, '7|9', 'a named one';
    my role P[$p (:key($k), :value($v))] { method v { "$k=$v" } }
    my class E does P[(a => 3)] { }
    is E.new.v, 'a=3', 'by name';
}

# Codepoint escapes and the grapheme of a line end.
nok "\r\n" ~~ /\x0D\n/, '\x0D does not join \n';
nok "\r\n" ~~ /\c[CR]\n/, 'nor does \c[CR]';
nok "\r\n" ~~ /\r\x0A/, 'nor \r a \x0A';
nok "\r\n" ~~ /\x0D\x0A?/, 'a quantified \x0A stands alone';
nok "e\x301" ~~ /e\x301?/, 'and a quantified mark';
ok "\r\n" ~~ /\x0D\x0A/, '\x0D\x0A is the line end';
ok "\r\n" ~~ /\r\n/, 'and so is \r\n';
ok "\rx" ~~ /\r\x[78]/, 'a lone \r in front of another escape';
ok "e\x301" ~~ /e\x301/, 'a mark joins its base';

{
    my multi k(num $a, int $b) { 'nat' }
    my multi k(num $a, Int $b) { 'box' }
    my num $n = 1e0;
    my int $i = 5;
    is k($n, 1), 'box', 'a literal beside a num is an Int';
    is k($n, $i), 'nat', 'a native variable is native';
    my multi w(int $a, int $b) { 'nat' }
    my multi w(int $a, Int $b) { 'box' }
    my $v = 5;
    is w($i, 1), 'nat', 'a literal beside an int is native';
    is w($i, 5 + 1), 'nat', 'also a computed one';
    is w($i, $v), 'box', 'an Int variable is not';
    is w($i, 9223372036854775808), 'box', 'nor is a big literal';
}

{
    my sub i(int $x) { $x }
    my sub u(uint $x) { $x }
    my sub n(num $x) { $x }
    my sub s(str $x) { $x }
    my sub b(int8 $x) { $x }
    sub message(&code) { code(); return 'lived'; CATCH { default { return .message } } }
    is message({ i(Int) }), 'Cannot unbox a type object (Int) to int.', 'a type object for an int';
    is message({ b(Int) }), 'Cannot unbox a type object (Int) to int.', 'for an int8';
    is message({ u(Int) }), 'Cannot unbox a type object (Int) to an unsigned int.', 'for a uint';
    is message({ n(Num) }), 'Cannot unbox a type object (Num) to a num.', 'for a num';
    is message({ s(Str) }), 'Cannot unbox a type object (Str) to a str.', 'for a str';
    is message({ i(Nil) }), 'Cannot unbox a type object (Nil) to int.', 'Nil for an int';
    my sub d(int:D $x) { $x }
    is message({ d(Int) }), 'Cannot unbox a type object (Int) to int.', 'for an int:D';
    my sub named-byte(int8 :$x) { $x }
    is named-byte(x => 300), 44, 'a named int8 parameter wraps';
    class BoundDefinite { has Int:D $.v is built(:bind) is required }
    throws-like { BoundDefinite.new(v => Int) }, X::TypeCheck::Binding,
        'a bound attribute refuses a type object', message => /'expected Int:D but got Int (Int)'/;
    my sub nm(int :$x) { $x }
    is message({ nm(x => Int) }), 'Cannot unbox a type object (Int) to int.', 'for a named int';
}

{
    my $x of Positional[my class D1 { method x { 3 } }];
    is D1.x, 3, 'a class declared in the type of an `of` trait';
    my $y of Hash[my enum E1 <e1a e1b>];
    is e1b.value, 1, 'an enum';
}

{
    my @seen;
    for (any((1, 2).Seq, [9]),) -> @r { @seen.push: @r[0] }
    is-deeply @seen, [1, 9], 'a junction threads through an @ parameter of a loop';
    @seen = ();
    for (any({a => 1}, {a => 2}),) -> %r { @seen.push: %r<a> }
    is-deeply @seen, [1, 2], 'and through a % one';
}

# Rakudo refuses it since 2026.12.
for 'sub a(int %h) { }', 'sub a(str %h) { }', '-> int %h { }', 'my $x = sub (num %h) { }' {
    if $*RAKU.compiler.name eq 'mutsu' {
        throws-like $_, X::Comp::NYI, "no native hash parameter: $_";
    }
    else {
        pass $_;
    }
}

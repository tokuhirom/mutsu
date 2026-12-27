use v6;
use Test;

# More rows of rakudo's own tests (#25082).

plan 45;

# A native parameter that gets a value of another kind.
sub native-int(int $x) { $x }
sub native-num(num $x) { $x }
sub native-str(str $x) { $x }
sub native-uint(uint $x) { $x }
{
    my $text = "a";
    my $number = 1;
    throws-like { native-int($text) }, Exception,
        message => /'cannot unbox to a native integer: P6opaque, Str'/, 'a Str for an int';
    throws-like { native-num($text) }, Exception,
        message => /'cannot unbox to a native number: P6opaque, Str'/, 'a Str for a num';
    throws-like { native-str($number) }, Exception,
        message => /'cannot unbox to a native string: P6opaque, Int'/, 'an Int for a str';
    throws-like { native-uint($text) }, Exception,
        message => /'cannot unbox to a native' .* 'P6opaque, Str'/, 'a Str for a uint';
}

# What a call says at compile time.
sub refuted($code, $why) {
    throws-like $code, X::TypeCheck::Argument, $why;
}
refuted 'sub f(num $x) { }; say 1; f("a")', 'a literal Str for a num';
refuted 'sub f(int $x) { }; say 1; f("a")', 'a literal Str for an int';
refuted 'sub f(int $x) { }; say 1; f(1e0)', 'a literal Num for an int';
refuted 'sub f(str $x) { }; say 1; f(1)', 'a literal Int for a str';
refuted 'sub f(num $x) { }; say 1; f(1)', 'a literal Int for a num';
throws-like 'sub f(int8 $x) { }; f(Int)', Exception,
    message => 'Cannot unbox a type object (Int) to int.', 'a type object for an int8';
refuted 'sub f(Str $x) { }; my int $s = 3; f($s)', 'a native variable is judged as its box';
lives-ok { EVAL 'sub f(Cool $x) { }; my int $s = 3; f($s)' }, 'a native variable for a Cool';
lives-ok { EVAL 'sub f(num $x) { }; my $v = 1e0; f($v)' }, 'a boxed variable is not judged';

# A Junction item of a loop runs a typed block once for each of its values.
sub turns(&body) { my @seen; body(@seen); @seen.sort.List }
is-deeply turns(-> @s { for any(1, 2), 3 -> Int $a, Int $b { @s.push: "$a $b" } }),
    ("1 3", "2 3"), 'a Junction first of two';
is-deeply turns(-> @s { for 3, any(1, 2) -> Int $a, Int $b { @s.push: "$a $b" } }),
    ("3 1", "3 2"), 'a Junction second of two';
is-deeply turns(-> @s { for any(1, 2), any(3, 4) -> Int $a, Int $b { @s.push: "$a $b" } }),
    ("1 3", "1 4", "2 3", "2 4"), 'two Junctions';
is-deeply turns(-> @s { for 3, any(1, 2) -> $a, Int $b { @s.push: "$a $b" } }),
    ("3 1", "3 2"), 'an untyped parameter beside it';
is-deeply turns(-> @s { for (all(1, 2),) -> Int $a { @s.push: $a } }), (1, 2), 'an all Junction';
is-deeply turns(-> @s { for (any(1, 2),) -> Int $a { next if $a == 1; @s.push: $a } }), (2,), 'next';
{
    my @r = do for any(1, 2), 3 -> Int $a, Int $b { $a + $b };
    is @r.elems, 1, 'one answer for the item';
    isa-ok @r[0], Junction, 'which is a Junction';
    ok @r[0] == 4, 'of the answers';
    ok @r[0] == 5, 'of every turn';
    my @m = (any([1, 2], [3]),).map(-> @a { @a.elems });
    isa-ok @m[0], Junction, 'a map with an array parameter';
    ok @m[0] == 2 && @m[0] == 1, 'counts each';
}

# Terms that take no adverb.
sub no-adverb($code, $why) { throws-like $code, X::Syntax::Adverb, $why }
no-adverb 'class C { method m { ::?CLASS:D } }', '::?CLASS:D as a term';
no-adverb 'class C { method m { ::?CLASS :foo } }', '::?CLASS :foo';
no-adverb 'role R { method m { ::?ROLE:D } }', '::?ROLE:D as a term';
no-adverb 'class C { method m { self :foo } }', 'self :foo';
no-adverb 'class C { method m { self:D } }', 'self:D';
no-adverb '(1, 2) [Z] (3, 4) :foo', '[Z]';
no-adverb '1 [,] 2 :foo', '[,]';
no-adverb '1 [and] 2 :foo', '[and]';
{
    my class C {
        method coerced { Int(::?CLASS:D).^name }
        method typed(::?CLASS:D $x:) { 1 }
        method same { self eqv self }
    }
    is C.coerced, 'Int(C:D)', '::?CLASS:D as the source of a coercion type';
    my constant T = Metamodel::CoercionHOW.new_type(Int, Str);
    is T.^name, 'Int(Str)', 'CoercionHOW.new_type makes a coercion type';
    is-deeply T.^target_type, Int, 'its target';
    is-deeply T.^constraint_type, Str, 'its source';
    my sub coerced(T $a) { $a }
    is-deeply coerced("5"), 5, 'and a parameter of it coerces';
    is C.new.typed, 1, '::?CLASS:D in a signature';
    ok C.new.same, 'self before an infix';
}
{
    my class A { multi method k(int $a) { "native" }; multi method k(Int $a) { "boxed" } }
    my int $n = 5;
    my $b = 5;
    is A.k($n), "native", 'a native variable picks the native candidate';
    is A.k($b), "boxed", 'a boxed one the boxed candidate';
    is A.k(5), "boxed", 'and so does a literal';
}
{
    my int $i = 1;
    my multi foo(int $a, int $b) { "native" }
    my multi foo(int $a, Int $b) { "boxed" }
    is &foo($i, 3), &foo($i, 3), 'a multi with a native and a literal argument';
    is &foo($i, $i), "native", 'two natives';
}

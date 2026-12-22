use Test;

# Constructs that parsed as rakudo does but ran differently (#23068).

# `my ($a is default(D), ...) = Nil`: the default, not the type object.
{
    my ($a is default(1), $b) = Nil, 2;
    is $a, 1, 'Nil in a list assignment resets to the default';
    is $b, 2, 'the next target gets its value';
    my ($c is default(1)) = Nil;
    is $c, 1, 'a lone target with a lone Nil';
    my ($d, $e is default(3)) = 1;
    is $e, 3, 'a target without a value';
    my ($f, $g) is default(4) = 1, Nil;
    is $g, 4, 'a default for the group';
    my ($h is default(5), $i) = 6, 7;
    is $h, 6, 'a value is kept';
    my Int ($j, $k) = 1, Nil;
    is-deeply $k, Int, 'without a default: the type object';
    my ($l) = Nil;
    is-deeply $l, Any, 'an untyped lone target';
}

# An associative slice of a value without keys.
throws-like { ([+]<1 2>)[0].Str }, Exception,
    message => /'Type Int does not support associative indexing.'/,
    '[+]<1 2> subscripts the reduction';
throws-like { (1, 2)<a b>[1].Str }, Exception,
    message => /'Type List does not support associative indexing.'/, 'a List';
throws-like { my @a = 1, 2; @a<a b>[0].Str }, Exception,
    message => /'Type Array does not support associative indexing.'/, 'an Array';
is 5<a b>.elems, 2, 'one Failure for each key';
is-deeply 5<a b>.map({ .defined }).List, (False, False), '... which is undefined';
is-deeply 5{()}, (), 'no keys, no error';
is-deeply (a => 1)<a b>, (1, Nil), 'a Pair has one key';
is-deeply (a => 1){*}, (1,), 'all keys of a Pair';

# A vulgar fraction is a postfix, not part of the name.
{
    my $x = 3;
    is $x½, 3.5, '$x½';
    is $x², 9, '$x²';
    my $x٣ = 4;
    is $x٣, 4, 'a decimal digit continues a name';
}

# A sub-signature after a type capture or a type.
{
    sub capture(::T (Int $x)) { T.^name ~ $x }
    is capture(\(3)), 'Capture3', '::T captures the type of the argument';
    is capture([3]), 'Array3', '... of an Array';
    sub typed(Array (Int $x)) { $x }
    is typed([3]), 3, 'a type before a sub-signature';
    dies-ok { typed((3,)) }, '... is checked';
    sub constrained(($x) where *.elems == 1) { $x }
    is constrained([3]), 3, 'a where clause after a sub-signature';
    sub refused(($x) where *.elems == 2) { $x }
    dies-ok { refused([3]) }, '... is checked';
}

# `a:x()` calls the sub that `sub a:x()` declares.
{
    sub a:x() { 5 }
    is a:x(), 5, 'a:x()';
    sub b:x(3) { 6 }
    is b:x(3), 6, 'b:x(3)';
    is b:x<3>(), 6, 'b:x<3>()';
    sub c:x["d"]() { 7 }
    is c:x<d>(), 7, 'c:x["d"]';
    sub e(:$x) { $x }
    is e(:x(4)), 4, 'an adverb of a plain call is still an argument';
}

# A pragma statement in a semilist.
is-deeply (use Test; 3), (Nil, 3), '(use Test; 3)';
is-deeply (3; use Test), (3, Nil), '(3; use Test)';
is-deeply (use Test), Nil, '(use Test)';
is [use Test; 3].elems, 2, '[use Test; 3]';
is-deeply (no strict; 3)[1], 3, '(no strict; 3)';
is-deeply (need Test; 3)[1], 3, '(need Test; 3)';

# A qualifier that names no type is `Mu` in the error.
{
    my class C { }
    my class L { }
    throws-like { C.WHO::<a> }, X::Method::InvalidQualifier, message => /' on Mu '/, 'C.WHO::<a>';
    throws-like { C.new.Foo::foo }, X::Method::InvalidQualifier, message => /' on Mu '/, 'an unknown type';
    throws-like { C.L::foo }, X::Method::InvalidQualifier, message => /' on L '/, 'a lexical class';
}

# A term named by a symbol is one in an EVAL too.
{
    my \term:<•> = 4;
    is EVAL('•'), 4, 'my \term:<•>';
    sub term:<ℵ₁> { 5 }
    is EVAL('ℵ₁'), 5, 'sub term:<ℵ₁>';
}

done-testing;

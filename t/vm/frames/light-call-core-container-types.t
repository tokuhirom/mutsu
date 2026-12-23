# Subs with parameters of a core container type, a user type beside named
# parameters, or a coercion to a core scalar type, called often enough to use
# the light call paths (ADR-23196 C3).
use Test;

plan 50;

class T { has $.n }
class Pos does Positional { method AT-POS($i) { $i * 10 }; method elems { 3 } }
class Conv { method Real { 7 }; method Numeric { 7 }; method Str { "conv" }; method Int { 8 } }

sub often(&c) { my $r; $r = c() for ^5; $r }

sub pos(Positional:D $w) { $w.elems }
my @a = 1, 2, 3;
is often({ pos(@a) }), 3, 'Positional:D takes an Array variable';
is often({ pos((1, 2)) }), 2, '... a List';
is often({ pos($[1, 2, 3, 4]) }), 4, '... an itemized Array';
is often({ pos(Pos.new) }), 3, '... an object that does the role';
throws-like { pos(3) }, X::TypeCheck::Binding::Parameter, '... and refuses an Int';
throws-like { pos({ :a }) }, X::TypeCheck::Binding::Parameter, '... and a Hash';
throws-like { pos(Array) }, X::Parameter::InvalidConcreteness, '... and a type object';

sub assoc(Associative $h) { $h<a> }
my %h = a => 1;
is often({ assoc(%h) }), 1, 'Associative takes a Hash variable';
is often({ assoc(Map.new((a => 2))) }), 2, '... a Map';
throws-like { assoc([1]) }, X::TypeCheck::Binding::Parameter, '... and refuses an Array';

sub arr(Array:D $x) { $x.^name }
sub lst(List:D $x) { $x.^name }
sub hsh(Hash:D $x) { $x.^name }
is often({ arr(@a) }), 'Array', 'Array:D takes an Array';
throws-like { arr((1, 2)) }, X::TypeCheck::Binding::Parameter, '... and refuses a List';
is often({ lst((1, 2)) }), 'List', 'List:D takes a List';
is often({ lst(@a) }), 'Array', '... and an Array';
is often({ hsh(%h) }), 'Hash', 'Hash:D takes a Hash';
throws-like { hsh(Map.new((a => 2))) }, X::TypeCheck::Binding::Parameter, '... and refuses a Map';

# The parameter holds the caller's container, and is readonly itself.
sub push-it(Positional:D $w, $v) { $w.push($v); $w.elems }
my @p;
push-it(@p, $_) for ^5;
is @p.join(','), '0,1,2,3,4', 'a push through the parameter reaches the caller';
sub flat-it(Positional $w) { my $n = 0; $n++ for $w; $n }
is often({ flat-it(@a) }), 3, 'a Positional parameter iterates its elements';
sub item-it(Array $w) { my $n = 0; $n++ for $w; $n }
is often({ item-it(@a) }), 1, 'an Array parameter is one item';
sub assign-it(Positional:D $w) { $w = 3 }
pos(@a);
dies-ok { assign-it(@a) } for ^2;

# A user type and a container type beside named parameters.
sub ins(T:D $t, Positional:D $w, Real() :$value = 1, Real() :$bottom = $value --> Str) {
    return 'empty' unless $w.elems;
    "{$t.n} {$w.elems} {$value.^name}:$value {$bottom.^name}:$bottom"
}
my $t = T.new(n => 5);
is often({ ins($t, @a) }), '5 3 Int:1 Int:1', 'defaults, the second from the first';
is often({ ins($t, @a, value => 2.5) }), '5 3 Rat:2.5 Rat:2.5', 'one given';
is often({ ins($t, @a, value => 2, bottom => 3e0) }), '5 3 Int:2 Num:3', 'both given';
is often({ ins($t, @a, bottom => 4) }), '5 3 Int:1 Int:4', 'the later one given';
is often({ ins($t, @a, value => '2.5') }), '5 3 Rat:2.5 Rat:2.5', 'a Str is coerced';
is often({ ins($t, @a, value => Conv.new) }), '5 3 Int:7 Int:7', 'an object is coerced';
is often({ ins($t, []) }), 'empty', 'an early return';
is often({ ins(:value(9), $t, @a) }), '5 3 Int:9 Int:9', 'a named argument written first';
throws-like { ins(3, @a) }, X::TypeCheck::Binding::Parameter, 'a wrong object is refused';
throws-like { ins($t, 3) }, X::TypeCheck::Binding::Parameter, 'a wrong container is refused';
throws-like { ins($t, @a, 4) }, Exception, 'a surplus positional is refused';
throws-like { ins($t, @a, :other) }, Exception, 'an unknown named argument is refused';

# The same with no container among the arguments (the names travel apart from
# the values).
sub kv(T:D $t, Real() :$value = 1, :$tag = 'x' --> Str) { "{$t.n} {$value.^name}:$value $tag" }
my $four = 4;
is often({ kv($t, value => $four) }), '5 Int:4 x', 'one name, no coercion';
is often({ kv($t, tag => 'y', value => $four) }), '5 Int:4 y', 'two names';
my $text = '2.5';
is often({ kv($t, value => $text) }), '5 Rat:2.5 x', 'a Str is coerced';
is often({ kv($t, value => $text, tag => 'z') }), '5 Rat:2.5 z', '... beside another name';
my $three = 3;
throws-like { kv($three, value => $four) }, X::TypeCheck::Binding::Parameter, 'a wrong object is refused';
is often({ kv($t, value => $four) }), '5 Int:4 x', 'and the light call still works';

# Positional coercions.
sub key(Str() $k, Int() $n) { "{$k.^name}:$k {$n.^name}:$n" }
is often({ key('a', 1) }), 'Str:a Int:1', 'values that need no coercion';
is often({ key(5, '6') }), 'Str:5 Int:6', 'values that need one';
is often({ key(Conv.new, 2.7) }), 'Str:conv Int:2', 'an object and a Rat';
is often({ key('b', 1) }), 'Str:b Int:1', 'and again none';

# A default that is an earlier named parameter.
sub chain(:$a = 1, :$b = $a, :$c = $b) { "$a $b $c" }
is often({ chain() }), '1 1 1', 'a chain of defaults';
is often({ chain(:b(2)) }), '1 2 2', '... from the middle';
sub computed(:$a = 2 * 3, :$b = $a) { "$a $b" }
is often({ computed() }), '6 6', 'a default that reads a computed default';
is often({ computed(:a(1)) }), '1 1', '... or a given value';
sub copied(:$a is copy = 1, :$b = $a) { $a = 9; "$a $b" }
is often({ copied() }), '9 1', 'an is copy parameter does not alias the next';

# A user type of the same name as a core one.
{
    my class Positional { has $.v }
    sub own(Positional:D $w) { $w.v }
    is often({ own(Positional.new(v => 4)) }), 4, 'a lexical class shadows the core role';
    throws-like { own([1, 2]) }, X::TypeCheck::Binding::Parameter, '... and an Array is not one';
}

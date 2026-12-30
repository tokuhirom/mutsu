use Test;

plan 54;

# `.can(NAME)` on objects, type objects and plain values, asked repeatedly
# so that a remembered answer is looked at too.

class A { has $.v = 1; has $!p = 2; method foo($x) { "foo$x" }; method over() { 'A' }; method !priv() { } }
class B is A { method bar() { 2 }; method over() { 'B' } }
my $o = B.new;
sub thrice(&f) { f(); f(); f() }

# -- What is found

is thrice({ $o.can('bar').elems }), 1, 'a method of the class';
is thrice({ $o.can('foo').elems }), 1, 'an inherited one';
is thrice({ $o.can('over').elems }), 2, 'one the class overrides';
is thrice({ $o.can('v').elems }), 1, 'an accessor';
is thrice({ $o.can('nope').elems }), 0, 'none';
is thrice({ $o.can('p').elems }), 0, 'no accessor for a private attribute';
is thrice({ $o.can('priv').elems }), 0, 'no private method';
is thrice({ $o.^can('priv').elems }), 0, 'nor for `.^can`';
ok thrice({ $o.can('gist').elems }) > 0, 'one of Mu';
is thrice({ B.can('bar').elems }), 1, 'on a type object';
is thrice({ A.can('bar').elems }), 0, 'a parent has not its child\'s';
is thrice({ $o.can('foo')[0].($o, 5) }), 'foo5', 'the method can be called';
is thrice({ $o.can('over')[0].($o) }), 'B', 'the nearest first';
is thrice({ $o.can('over')[1].($o) }), 'A', 'then the parent\'s';
is thrice({ $o.can('bar')[0].name }), 'bar', 'its name';
nok thrice({ so $o.can('nope') }), 'false when there is none';
ok thrice({ so $o.can('bar') }), 'true when there is one';
ok thrice({ $o.can('bar') ~~ Positional }), 'a list';

# -- A name in a variable, and one that is no Str

my $name = 'bar';
is thrice({ $o.can($name).elems }), 1, 'a name in a variable';
$name = 'nope';
is thrice({ $o.can($name).elems }), 0, 'a changed one';
class Named { method Str() { 'bar' } }
is thrice({ $o.can(Named.new.Str).elems }), 1, 'a computed name';

# -- Plain values

is thrice({ "abc".can('uc').elems > 0 }), True, 'Str';
is thrice({ "abc".can('nope').elems }), 0, 'Str without it';
is thrice({ 42.can('is-prime').elems > 0 }), True, 'Int';
is thrice({ 42.can('uc').elems > 0 }), True, 'Int, one of Cool';
is thrice({ 1.5.can('nude').elems > 0 }), True, 'Rat';
is thrice({ 42.can('nude').elems > 0 }), 42.^can('nude').elems > 0, 'Int agrees with .^can';
is thrice({ 1e0.can('sin').elems > 0 }), True, 'Num';
is thrice({ [1].can('push').elems > 0 }), True, 'Array';
is thrice({ True.can('pred').elems > 0 }), True, 'Bool';
is thrice({ Str.can('uc').elems > 0 }), True, 'a built-in type object';

# -- Objects that answer otherwise

class Own { method can($n) { "own $n" } }
is thrice({ Own.new.can('x') }), 'own x', 'a method `can` of the class';
class OwnChild is Own { }
is thrice({ OwnChild.new.can('x') }), 'own x', 'an inherited one';
is thrice({ OwnChild.can('y') }), 'own y', 'on the type object';
role R { method from-role() { 1 } }
class DoesR does R { }
is thrice({ DoesR.new.can('from-role').elems }), 1, 'a method of a role';
my $mixed = B.new but R;
is thrice({ $mixed.can('from-role').elems }), 1, 'one that is mixed in';
is thrice({ $o.can('from-role').elems }), 0, 'and not on the original';
my $str-mixed = 'abc' but R;
is thrice({ $str-mixed.can('from-role').elems }), 1, 'mixed into a Str';
class Fall { method FALLBACK($n) { $n } }
is thrice({ Fall.new.can('zork').elems }), 0, 'FALLBACK is not asked';
class Acc { has $.can = 'attr' }
is thrice({ Acc.new.can }), 'attr', 'an attribute called `can`';
class MyStr is Str { method extra() { 1 } }
is thrice({ MyStr.new.can('extra').elems }), 1, 'a subclass of Str';
is thrice({ MyStr.new.can('uc').elems > 0 }), True, 'with the methods of Str';
enum Colour <Red Green>;
is thrice({ Red.can('pred').elems > 0 }), True, 'an enum value';

# -- A class that changes

is thrice({ A.can('later').elems }), 0, 'before `^add_method`';
A.^add_method('later', method () { 'late' });
A.^compose;
is thrice({ A.can('later').elems }), 1, 'after it';
is thrice({ $o.can('later')[0].($o) }), 'late', 'seen from the child class';
{
    use MONKEY-TYPING;
    is thrice({ 'x'.can('shout-it').elems }), 1, 'an augmented Str';
    augment class Str { method shout-it() { self.uc ~ '!' } }
    is thrice({ 'x'.can('shout-it')[0].('x') }), 'X!', 'its method is called';
}

# -- Other ways to write the call

is thrice({ $o."can"('bar').elems }), 1, 'a quoted name';
is thrice({ $o.?can('bar').elems }), 1, '.?can';
is thrice({ $_ = $o; .can('bar').elems }), 1, 'on the topic';
my &m = $o.can('foo')[0];
is thrice({ m($o, 1) }), 'foo1', 'kept in a variable';
dies-ok { $o.can('bar').push(1) }, 'the list is immutable';
is $o.can('bar').elems, 1, 'and the next answer is the same';

use v6;
use Test;

# A role mixed into a type's HOW leaves the methods of the HOW's class in place,
# also those spelled like a list method (`join`, `first`) whose built-in form
# would refuse the type object it gets as its first argument (Red's `.^join`).

plan 6;

class JoiningHOW is Metamodel::ClassHOW {
    method join(\type, \to, :$name)  { "join {type.^name} {to.^name} $name" }
    method first(\type, $x)          { "first $x" }
}

my \T = JoiningHOW.new_type(:name<T>);
T.^compose;
is T.^join(Int, :name<a>), 'join T Int a', 'before the role is mixed in';

T.HOW does role { method tables(\type) { [type] } };
is T.^tables.elems, 1, 'the method of the role';
is T.^join(Int, :name<b>), 'join T Int b', '.^join after the mixin';
is T.^first(4), 'first 4', '.^first after the mixin';
is T.HOW.join(T, Int, :name<c>), 'join T Int c', '.HOW.join after the mixin';

sub through-a-parameter(Mu:U \type) { type.^join(Str, :name<d>) }
is through-a-parameter(T), 'join T Str d', 'on a type object in a sigilless parameter';

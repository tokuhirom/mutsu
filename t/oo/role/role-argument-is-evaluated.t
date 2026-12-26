use v6;
use Test;

# An argument of a role in a `does` clause is an expression. It was taken for
# a type whenever it was spelled with nothing but letters, digits, brackets
# and `::` (#24669).

plan 28;

role R[$n] { method m { $n } }
role N[$n, :$k] { method m { $n, $k } }
role L[@a] { method m { @a.elems } }

sub add-one($x) { $x + 1 }
sub f($x) { $x * 2 }
package P {
    our constant K = 7;
    our sub g { 8 }
    class Q { method z { 9 } }
}
enum Colour <Red Green>;

class ListArg does R[(1,2)] { }
is-deeply ListArg.new.m, (1, 2), 'a list in parentheses';

class EmptyList does R[()] { }
is-deeply EmptyList.new.m, (), 'an empty list';

class OneItem does R[(1,)] { }
is-deeply OneItem.new.m, (1,), 'a list of one item';

class Nested does R[((1,2),3)] { }
is-deeply Nested.new.m, ((1, 2), 3), 'a nested list';

class TypeList does R[(Int, Str)] { }
is-deeply TypeList.new.m, (Int, Str), 'a list of types';

class ArrayArg does R[[P::Q, Int]] { }
is-deeply ArrayArg.new.m, [P::Q, Int], 'an array that holds a qualified type';

class ParenValue does R[(1)] { }
is-deeply ParenValue.new.m, 1, 'a value in parentheses';

class ParenType does R[(Int)] { }
is-deeply ParenType.new.m, Int, 'a type in parentheses';

class Call does R[f(3)] { }
is Call.new.m, 6, 'a call';

class KebabCall does R[add-one(3)] { }
is KebabCall.new.m, 4, 'a call of a routine with a hyphen in its name';

class QualifiedCall does R[P::g()] { }
is QualifiedCall.new.m, 8, 'a call of a qualified routine';

class QualifiedConstant does R[P::K] { }
is QualifiedConstant.new.m, 7, 'a qualified constant';

class QualifiedEnum does R[Colour::Green] { }
ok QualifiedEnum.new.m === Green, 'a qualified enum value';

class CallOnType does R[P::Q.z] { }
is CallOnType.new.m, 9, 'a method call on a qualified type';

# What is a type stays one.
class QualifiedType does R[P::Q] { }
ok QualifiedType.new.m === P::Q, 'a qualified type';

class Smiley does R[Str:D] { }
is Smiley.new.m.^name, 'Str:D', 'a type with a smiley';

class Coercion does R[Int(Str)] { }
is Coercion.new.m.^name, 'Int(Str)', 'a coercion type';

class Curried does R[Array[P::Q]] { }
is Curried.new.m.^name, 'Array[P::Q]', 'a parameterized type';

# Several arguments, and parameters with a sigil.
class WithNamed does N[(1,2), :k(3,4)] { }
is-deeply WithNamed.new.m, ((1, 2), (3, 4)), 'a list beside a named argument';

class ConstantAndList does N[P::K, :k((5, 6))] { }
is-deeply ConstantAndList.new.m, (7, (5, 6)), 'a constant beside a named list';

class ArrayParameter does L[(1,2,3)] { }
is ArrayParameter.new.m, 3, 'a list for an @ parameter';

class EmptyArrayParameter does L[()] { }
is EmptyArrayParameter.new.m, 0, 'an empty list for an @ parameter';

# The other places a role is composed in.
class Also { also does R[(9,0)] }
is-deeply Also.new.m, (9, 0), '`also does`';

role Sub does R[(5,6)] { }
class ThroughRole does Sub { }
is-deeply ThroughRole.new.m, (5, 6), 'a role that does a role';

role SubCall does R[f(5)] { }
class ThroughRoleCall does SubCall { }
is ThroughRoleCall.new.m, 10, 'a role that does a role, with a call';

is-deeply (class :: does R[(3,4)] { }).new.m, (3, 4), 'an anonymous class';

class Inherits is Int does R[(7,8)] { }
is-deeply Inherits.new(1).m, (7, 8), 'a class with a parent';

{
    my sub h($x) { $x ~ '!' }
    class Lexical does R[h(1)] { }
    is Lexical.new.m, '1!', 'a call of a lexical routine';
}

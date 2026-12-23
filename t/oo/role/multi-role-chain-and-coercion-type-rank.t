use v6;
use Test;

# A class does every role its own roles do, however long the chain, and so does
# a class that inherits from it. Such a role is wider than the class (Red's
# `compare(Red::AST, Red::AST::So)` was reported ambiguous).

plan 14;

role Base {}
role Op does Base {}
role Unary does Op {}
class So does Unary {}
class Sub is So {}
class Other does Base {}

multi one(Base) { 'Base' }
multi one(So) { 'So' }
is one(So.new), 'So', 'a class is narrower than a role three steps up';
is one(So), 'So', 'so is its type object';
is one(Sub.new), 'So', 'and for an instance of a subclass';
is one(Other.new), 'Base', 'another class takes the role candidate';

multi two(Base $, Base $) { 'Base Base' }
multi two(So $, Base $) { 'So Base' }
multi two(Base $, So $) { 'Base So' }
is two(Other.new, So.new), 'Base So', 'the second parameter decides';
is two(So.new, Other.new), 'So Base', 'the first parameter decides';

multi three(Base) { 'Base' }
multi three(Op) { 'Op' }
multi three(Any) { 'Any' }
is three(So.new), 'Op', 'the nearer of two roles wins';
is three(Sub.new), 'Op', 'also when a parent class composes them';

# A coercion type object dispatches as its target type.
multi type(Mu) { 'Mu' }
multi type(Str) { 'Str' }
multi type(Int) { 'Int' }
is type(Str(Int)), 'Str', 'Str(Int) is a Str';
is type(Int(Str)), 'Int', 'Int(Str) is an Int';
nok Str(Int) ~~ Int, 'Str(Int) is no Int';
nok Int(Str) ~~ Str(Str), 'Int(Str) is no Str(Str)';
ok Int(Str) ~~ Int(), 'Int(Str) is an Int()';

class Driver {
    multi method name-of(Mu) { 'mu' }
    multi method name-of(Str) { 'text' }
    multi method name-of(Int) { 'integer' }
}
is Driver.name-of(Str(Int)), 'text', 'a method candidate too';

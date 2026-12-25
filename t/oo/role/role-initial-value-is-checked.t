use Test;

# The value `R(v)` gives to the role's one public attribute is assigned to it:
# converted and checked as any assignment to the attribute is (#24139).

plan 27;

role Typed { has Int $.x is rw }
class A { }

sub refused($expected, $got, &code, $name) {
    throws-like &code, X::TypeCheck::Assignment, $name,
        message => / 'expected ' $expected ' but got ' $got /;
}

# A `$` attribute
is (1 but Typed(5)).x, 5, 'a value of the type is stored';
refused 'Int', 'Str ("a")', { 1 but Typed("a") }, 'but on a value';
refused 'Int', 'Str ("a")', { my $n = 1; $n does Typed("a") }, 'does on a value';
refused 'Int', 'Rat (1.5)', { my $a = A.new; $a does Typed(1.5) }, 'does on an object';
refused 'Int', 'Str ("a")', { A.new but Typed("a") }, 'but on an object';
refused 'Int', 'Str (Str)', { my $t = Str; 1 but Typed($t) }, 'a type object in a variable';

role Coercing { has Int() $.x is rw }
is-deeply (1 but Coercing("5")).x, 5, 'a coercion type converts the value';
is-deeply (A.new but Coercing("5")).x, 5, 'and so on an object';

role Limited { has $.x is rw where * > 3 }
is (1 but Limited(7)).x, 7, 'a where clause accepts a value';
refused '<anon>', 'Int (2)', { 1 but Limited(2) }, 'and refuses another';
refused '<anon>', 'Int (2)', { my $a = A.new; $a does Limited(2) }, 'and so on an object';

role Code { has &.x }
is (1 but Code({ 5 })).x.(), 5, 'an & attribute takes code';
refused 'Callable', 'Int (5)', { 1 but Code(5) }, 'and nothing else';

role Hidden { has $!p = 3; has $.x; method p { $!p } }
given 1 but Hidden(5) {
    is .x, 5, 'the value goes to the public attribute';
    is .p, 3, 'not to the private one before it';
}

# An `@` or `%` attribute
role List { has @.x }
is-deeply (1 but List([1, 2])).x, [[1, 2],], 'an array is the one element of an @ attribute';
is-deeply (A.new but List((1, 2))).x, [(1, 2),], 'and so is a list on an object';
role Ints { has Int @.x }
throws-like { 1 but Ints(["a"]) }, X::TypeCheck::Assignment, 'the element is checked',
    message => / 'expected Int but got Array' /;

role Table { has %.x }
is-deeply (1 but Table([a => 1])).x, { a => 1 }, 'a % attribute is built from the value';
my %source = b => 2;
my $copied = 1 but Table(%source);
%source<c> = 3;
is-deeply $copied.x, { b => 2 }, 'and is a hash of its own';
throws-like { 1 but Table(5) }, X::Hash::Store::OddNumber, 'one value makes no hash';

# A type written as the argument names a coercion type.
throws-like { EVAL 'role Q { has $.x }; 1 but Q(Int)' }, X::Mixin::NotComposable,
    'R(Int) is a coercion type';

# An assignment through the accessor
my $n = 1 but Typed(3);
$n.x = 4;
is $n.x, 4, 'the accessor stores a value of the type';
refused 'Int', 'Str ("q")', { $n.x = "q" }, 'and refuses another';
is $n.x, 4, 'which leaves the attribute alone';
$n.x = Nil;
is-deeply $n.x, Int, 'Nil resets the attribute to its type';
my $c = 1 but Coercing(3);
$c.x = "7";
is-deeply $c.x, 7, 'the accessor converts to a coercion type';

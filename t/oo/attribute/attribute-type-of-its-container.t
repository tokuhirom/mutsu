use v6;
use Test;

# `.type` of an attribute is the type of the container the attribute holds.

plan 17;

my sub type-of(Mu \class) { class.^attributes[0].type.^name }

is type-of(class { has Int &.x }), "Callable[Callable[Int]]", 'a typed code attribute';
is type-of(class { has &.x }), "Callable", 'an untyped code attribute';
is type-of(class { has Int @.x }), "Positional[Int]", 'an array attribute';
is type-of(class { has Int @.x is Array }), "Array[Int]", 'an array attribute with a class';
is type-of(class { has @.x is List }), "List", 'one without an element type';
is type-of(class { has Int %.x is Hash }), "Hash[Int]", 'a hash attribute with a class';
is type-of(class { has Int %.x{Str} }), "Associative[Int,Str]", 'a keyed hash attribute';
is type-of(class { has %.x is BagHash[Str] }), "BagHash[Str]", 'a parameterized class';

my class Typed { has Int &.x }
is Typed.new(x => sub (--> Int) { 4 }).x.(), 4, 'a routine that returns the type is accepted';
throws-like { Typed.new(x => sub { 4 }) }, X::TypeCheck::Assignment, 'any other is refused';

my class Shared { my &.x = { 5 }; our Int &.y; my Int &.z = sub (--> Int) { 6 } }
is Shared.x.(), 5, 'a class-level code attribute';
is Shared.y.^name, "Callable[Int]", 'one without a value holds its type object';
is Shared.z.(), 6, 'a typed one';
Shared.x = { 7 };
is Shared.x.(), 7, 'one can be assigned to';

throws-like { Shared.z = { 8 } }, X::TypeCheck::Assignment, 'a typed one refuses a block';
is (class { my &.x }).x.^name, "Callable", 'an untyped one without a value holds Callable';

my class Table does Associative[Any, Int] { method AT-KEY($k) { "at $k" } }
my %h := Table.new;
is %h<a>, "at a", 'an object of a class that does a parameterized Associative binds to a hash';

use v6;
use Test;

# An `Array` or `Hash` of a coercion type: its name, its default, and what
# matches it.

plan 17;

my Int() @a = "1", "2";
is @a.default.^name, "Int", 'the default of an array is the type object of the target';
is @a[7].^name, "Int", 'as an element that was never stored is';
@a[0]:delete;
is @a[0].^name, "Int", 'as a deleted element is';
is @a.^name, "Array[Int(Any)]", 'the name of the array spells the source type';
my Int() %h = a => "1";
is %h.default.^name, "Int", 'the default of a hash is the type object of the target';

ok Array[Int].new ~~ Positional[Int()], 'an array of the target type';
ok Array[Str].new ~~ Positional[Int(Str)], 'an array of the source type';
ok Array[Int(Str)].new ~~ Positional[Int], 'an array of the coercion type is one of its target';
nok Array[Int(Str)].new ~~ Positional[Str], 'and none of its source';
nok Array.new ~~ Positional[Int()], 'an array without an element type';
ok Hash[Int].new ~~ Associative[Int()], 'a hash of the target type';

multi arrays(Int() @c) { "coercive" }
multi arrays(@c) { "plain" }
is arrays(Array[Int].new(1)), "coercive", 'a coercive array parameter is narrower than a plain one';
is arrays([1]), "plain", 'and does not take a plain array';
multi hashes(Int() %c) { "coercive" }
multi hashes(%c) { "plain" }
is hashes(Hash[Int].new), "coercive", 'a coercive hash parameter is narrower than a plain one';
is hashes({ a => 1 }), "plain", 'and does not take a plain hash';

sub only-coercive(Int() @c) { @c }
throws-like { only-coercive([1, 2]) }, X::TypeCheck::Binding::Parameter,
    message => / 'Positional[Int(Any)]' /, 'the refusal names the source type';

sub natural(--> UInt()) { "-3" }
throws-like { natural() }, X::Coerce::Impossible, 'what coerces to a value outside the subset';

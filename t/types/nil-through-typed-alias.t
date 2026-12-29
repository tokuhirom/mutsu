use Test;

# `Nil` through an alias of a typed container resets that container (#25457).
plan 9;

{ my Int @a = 1, 2; for @a { $_ = Nil }; is-deeply @a.map(*.defined).List, (False, False), 'the topic'; }
{ my Int @a = 1, 2; for @a { 1 && ($_ = Nil) }; is @a.raku, 'Array[Int].new(Int, Int)', 'the topic, inside an expression'; }
{ my Int @a = 1, 2; for @a -> $x is rw { 1 && ($x = Nil) }; is @a.raku, 'Array[Int].new(Int, Int)', 'an `is rw` parameter'; }
{ my Int @a = 1, 2; for @a <-> $x { ($x = Nil); 1 }; is @a.raku, 'Array[Int].new(Int, Int)', 'a `<->` parameter'; }
{ my Int %h = a => 1; for %h.values { 1 && ($_ = Nil) }; ok %h<a> === Int, 'a value of a typed hash'; }
{ my Int $x = 1; for $x { 1 && ($_ = Nil) }; ok $x === Int, 'a typed scalar'; }
{ my Int @a = 1, 2; @a.map({ ($_ = Nil) }).eager; is @a.raku, 'Array[Int].new(Int, Int)', 'the topic of a `map`'; }
{ my @a is default(7) = 1, 2; for @a { 1 && ($_ = Nil) }; is-deeply @a.List, (7, 7), 'the default of an array'; }
{
    my Int @a = 1, 2;
    throws-like { for @a { 1 && ($_ = "x") } }, X::TypeCheck, 'another type is still refused';
}

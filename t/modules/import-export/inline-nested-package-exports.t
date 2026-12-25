use v6;
use Test;

# A constant, a type and an `our` variable are exported out of every package
# around the declaration, as a routine is (#24174).

plan 12;

module A1 { class I { constant K1 is export = 3 } }
module A2 { module I { constant K2 is export = 3 } }
module A3 { class I { class J3 is export { } } }
module A4 { module I { class J4 is export { } } }
module A5 { module I { role R5 is export { } } }
module A6 { module I { our $v6 is export = 4 } }
module A7 { class I { our @v7 is export = 4, 5 } }
module A8 { module I { class J8 is export(:x) { } } }
module A9 { module I { module N { constant K9 is export = 9 } } }

{ import A1; is K1, 3, 'a constant of a class' }
{ import A2; is K2, 3, 'a constant of a module' }
{ import A3; is J3.new.raku, 'A3::I::J3.new', 'a class of a class' }
{ import A4; is J4.new.raku, 'A4::I::J4.new', 'a class of a module' }
{ import A4::I; is J4.new.raku, 'A4::I::J4.new', 'the inner package is imported' }
{ import A5; ok 5 but R5 ~~ R5, 'a role of a module' }
{ import A6; is $v6, 4, 'an `our` variable of a module'; $v6 = 5 }
is $A6::I::v6, 5, 'which is the same variable';
{ import A7; is @v7, '4 5', 'an `our` array of a class' }
{ import A8 :x; is J8.new.raku, 'A8::I::J8.new', 'under a tag' }
{ import A9; is K9, 9, 'two packages deep' }
is A4::EXPORT::DEFAULT::.keys.join, 'J4', 'the stash of the outer package lists it';

use v6;
use lib 't/lib';
use Test;
use TypeNamesOfPackage;

# A type name written in a module's routine names the module's own type, also
# when the program that calls the routine has a type of the same name (#24231).

class Mark    { method who { 'program' } }
class Item    { method who { 'program' } }
class Hidden  { method who { 'program' } }
class Small   { }
class Mode    { }
class Oops    { }

constant M = TypeNamesOfPackage;

is M::bare-class(), 'module class', 'a class';
is M::bare-my-class(), 'module my class', 'a my class';
is M::class-name(), 'TypeNamesOfPackage::Item', 'the name of a class';
is-deeply M::matches(), (True, False), 'a subset';
is-deeply M::enum-type(), True, 'an enum';
is M::interpolated(), 'module class', 'a class in a string';
is M::anonymous-does(), 'module role', 'an anonymous class that does a role';
is M::anonymous-is(), 'module class', 'an anonymous class that is a class';
is M::inner-class-does(), 'module role', 'a my class that does a role';
is M::inner-class-is(), 'module class', 'a my class that is a class';
is M::inner-role-does(), 'module role', 'an anonymous role that does a role';
is M::mixed-in(), 'module role', 'a role mixed into a value';
is-deeply M::inner-subset(), True, 'the base of a subset';
is-deeply M::attributes(), ('module class', 'module class', 'TypeNamesOfPackage::Item'), 'the defaults of attributes';
is M::declared-does(), 'module role', 'a class of the module that does a role';
is M::typed-variable(), 'module class', 'a typed variable';
is M::parameter(), 'module class', 'a parameter';
is M::handled(), 'caught', 'an exception in a CATCH block';
is M::smartmatched(), 'yes', 'a when block';
is-deeply M::my-class-attribute(), ('TypeNamesOfPackage::Hidden', 'module my class'), 'an attribute of a my class type';
is M::my-class-argument(), 'module my class', 'a method parameter of a my class type';
is-deeply M::my-class-variable(), ('module my class', 2), 'variables of a my class type';
is M::my-class-parameter(), 'module my class', 'a parameter of a my class type with a smiley';
is Item.new.who, 'program', "the program's type stays the program's";

done-testing;

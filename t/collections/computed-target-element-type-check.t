use Test;

# An element store into a typed Hash or Array that an expression computed
# (an accessor on a temporary object, a routine's return value) checks the
# element type, as a store through a variable does (#22483).

plan 9;

class T { has Int %.h; has Int @.a }

throws-like { T.new.h<a> = "x" }, X::TypeCheck::Assignment,
    message => 'Type check failed for an element of %!h; expected Int but got Str ("x")',
    'a typed hash attribute on a temporary object';
throws-like { T.new.a[0] = "x" }, X::TypeCheck::Assignment,
    'a typed array attribute on a temporary object';

my Int %h;
sub hh { %h }
throws-like { hh()<a> = "x" }, X::TypeCheck::Assignment,
    message => 'Type check failed for an element of %h; expected Int but got Str ("x")',
    'a typed hash a routine returned';

my @a of Int;
sub aa { @a }
throws-like { aa()[0] = "x" }, X::TypeCheck::Assignment,
    message => 'Type check failed for an element of @a; expected Int but got Str ("x")',
    'a typed array a routine returned';

sub anon { Hash[Int].new }
throws-like { anon()<a> = "x" }, X::TypeCheck::Assignment,
    message => 'Type check failed in assignment; expected Int but got Str ("x")',
    'an anonymous Hash[Int]';

hh()<b> = 5;
is %h<b>, 5, 'a matching value is stored';
aa()[1] = 6;
is @a[1], 6, 'a matching array element is stored';

my Int:D %d;
sub dd { %d }
throws-like { dd()<a> = Int }, X::TypeCheck::Assignment, 'a :D element type refuses a type object';

my %plain;
sub pp { %plain }
pp()<a> = "x";
is %plain<a>, "x", 'an untyped hash takes any value';

use v6;
use lib 't/lib';
use Test;
use WritesItsExportedVariables :FIELDS;

# #25976, #25977, #25980: the importer's variable was apart from the one the
# module's routines write.

plan 7;

is $field, Any, 'not set yet';
is $number, 3, 'the value the module starts with';
fill('abc');
is $field, 'abc', 'a routine of the module sets the variable';
is $number, 3, 'the same for a typed one';
is-deeply @list, [<a b c>], 'and for an array';
is field-inside(), 'abc', 'the module reads what it wrote';
fill('zz');
is $field, 'zz', 'and a second write';

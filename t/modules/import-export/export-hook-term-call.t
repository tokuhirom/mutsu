use Test;
use lib 't/lib';

# A term that `sub EXPORT` hands over, called with parentheses (Russian,
# #24430): one that holds a type coerces, and one that holds Nil is Nil.
plan 8;

use HookTerms;

nok nothing().defined, 'nothing() is undefined';
is nothing().^name, 'Nil(Any)', 'and names a coercion';
ok nothing(3) === Nil, 'nothing(3) is Nil';
ok nothing === Nil, 'the bare term is Nil';
is Whole(3.5), 3, 'a type coerces';
is Whole().^name, 'Int(Any)', 'and names the coercion without an argument';
is five, 5, 'a plain value is a term';
is Nil().^name, 'Nil(Any)', 'Nil() names a coercion';

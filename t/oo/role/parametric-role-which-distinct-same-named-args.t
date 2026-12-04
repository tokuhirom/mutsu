use v6;
use Test;

# A parameterized role's identity tells apart arguments whose text is the
# same: two hashes holding different routines of one name make two types
# (#20289; the slang host caches its composition by `.WHICH`).

plan 3;

my role N[%h] { }
my %a = i => (anon sub i { 1 });
my %b = i => (anon sub i { 2 });

isnt N[%a].WHICH, N[%b].WHICH, 'arguments of the same text, different routines';
is N[%a].WHICH, N[%a].WHICH, 'the same argument is the same type';

my role T[::X] { }
is T[Int].WHICH, T[Int].WHICH, 'a type argument is its name';

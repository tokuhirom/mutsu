use v6;
use Test;

# `T[...]` gives a type arguments; a type that takes none is refused at compile
# time. A sub's result is subscripted as any other value (#23190).

plan 21;

sub answers-type { Int }
is answers-type[0].^name, 'Int', 'item 0 of the type a sub answers';
isa-ok answers-type[1], Failure, 'item 1 of it';
sub answers-list { (3, 4) }
is answers-list[1], 4, 'an item of the list a sub answers';
is answers-list[*-1], 4, '... from the end';

is Array[Int].^name, 'Array[Int]', 'a parameterized type';
is Array[].^name, 'Array', 'no arguments for a type that takes some';
constant Alias = Array;
is Alias[Int].^name, 'Array[Int]', 'a constant that holds a type';
is Int.[0].^name, 'Int', '`Int.[0]` reads an element';
is Int<>.^name, 'Int', '`Int<>` is the type';
is Nil<>.raku, 'Nil', '`Nil<>`';

for 'Int[]', 'Int[0]', 'Int:U[0]', 'List[Int]', 'Any[]' -> $code {
    throws-like $code, X::NotParametric, $code;
}
throws-like 'Nil[0]', X::NotParametric, 'Nil[0]', message => 'Any cannot be parameterized';
throws-like 'class K { }; K[Int]', X::NotParametric, 'a class';
throws-like 'module M { }; M[Int]', X::NotParametric, 'a module';

my $ran = False;
throws-like '$ran = True; sub never { Int[0] }', X::NotParametric, 'in a sub nothing calls';
nok $ran, '... before the program runs';
throws-like 'class Shadow { }; sub Shadow { Int }; Shadow[0]', X::NotParametric,
    'a class comes before the sub of its name';

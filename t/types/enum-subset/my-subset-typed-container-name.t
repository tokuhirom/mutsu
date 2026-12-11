use Test;

# A typed container whose element type is a lexical (`my`) subset or class
# names it by its source spelling, never by its storage name with the
# declaration-site id (#21034).

plan 12;

my subset U of Int where * > 5;
my class K {}

my U @b = 7;
is @b.raku, 'Array[U].new(7)', 'typed array .raku';
is @b.^name, 'Array[U]', 'typed array .^name';

my U %h = a => 7;
is %h.raku, '(my U % = :a(7))', 'typed hash .raku';
is %h.^name, 'Hash[U]', 'typed hash .^name';

my K @k;
is @k.^name, 'Array[K]', 'my class element type .^name';
is @k.raku, 'Array[K].new()', 'my class element type .raku';

is Array[U].new(7).raku, 'Array[U].new(7)', 'Array[U].new(...).raku';

try { Array[U].new(1) };
is $!.message, 'Type check failed in assignment; expected U but got Int (1)',
    'Array[U].new type-check message';
isa-ok $!, X::TypeCheck::Assignment, 'Array[U].new throws X::TypeCheck::Assignment';

try { Hash[U].new("a", 1) };
is $!.message, 'Type check failed in assignment; expected U but got Int (1)',
    'Hash[U].new type-check message';

try { Array[Int].new("a") };
is $!.message, 'Type check failed in assignment; expected Int but got Str ("a")',
    'Array[Int].new message with a Str';

try { Hash[Int].new("a", "b") };
is $!.message, 'Type check failed in assignment; expected Int but got Str ("b")',
    'Hash[Int].new message with a Str';

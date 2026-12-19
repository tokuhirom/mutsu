use Test;

# The default of a variable typed with a curried role (`my Positional[Int] $t`)
# is the curried role itself, and answers `.of` / `.keyof` from its arguments
# (#22725), as the `Positional[Int]` term does.

plan 9;

my Positional[Int] $t;
is $t.of.^name, 'Int', 'Positional[Int] default .of';
is ($t,).head.of.^name, 'Int', '.of on the value read out of the variable';

my Associative[Int, Str] $h;
is $h.of.^name, 'Int', 'Associative[Int,Str] default .of';
is $h.keyof.^name, 'Str', 'Associative[Int,Str] default .keyof';

my Associative[Int] $h1;
is $h1.keyof.^name, 'Str(Any)', 'Associative[Int] default .keyof is Str(Any)';

my class C { method m { 42 } }
my Positional[C] $c;
is $c.of.m, 42, 'a lexical class argument is the class itself';

my Callable[Str] $cb;
is $cb.of.^name, 'Str', 'Callable[Str] default .of';

is Positional[Int].of.^name, 'Int', 'the term keeps answering .of';
is Associative[Int, Str].keyof.^name, 'Str', 'the term keeps answering .keyof';

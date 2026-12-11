use Test;

# A lexical (`my`) subset is named by its source spelling in every type-check
# message, never by its storage name with the declaration-site id (#20990).

plan 7;

my subset U where 1 > 5;

sub h(U $x) {}
try h(5);
is $!.message, "Constraint type check failed in binding to parameter '\$x'; expected U but got Int (5)",
    'parameter binding';

my U @a;
try { @a[0] = 1 };
is $!.message, 'Type check failed for an element of @a; expected U but got Int (1)', 'array element';

my U %h;
try { %h<k> = 1 };
is $!.message, 'Type check failed for an element of %h; expected U but got Int (1)', 'hash element';

my U $s;
try { $s = 1 };
is $!.message, 'Type check failed in assignment to $s; expected U but got Int (1)', 'scalar assignment';

sub r(--> U) { 1 }
try r();
is $!.message, 'Type check failed for return value; expected U but got Int (1)', 'return value';

my U $b;
try { $b := 5 };
is $!.message, 'Type check failed in binding; expected U but got Int (5)', ':= binding';

my U @init;
try { @init = 1 };
is $!.message, 'Type check failed for an element of @init; expected U but got Int (1)', 'list assignment';

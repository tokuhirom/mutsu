use Test;

plan 9;

try { my ($a, &) = 1, 2 }
isa-ok $!, X::TypeCheck::Assignment;
like $!.message, /'assignment to &ANON_VAR_1; expected Callable'/,
    'a named variable does not consume an anonymous number';
try { my ($, &, &) = 1, {3}, 2 }
like $!.message, /'assignment to &ANON_VAR_4;'/,
    'a scalar and a callable each consume one number in a list';
my ($, $);
try { my (&, $) = 1, 2 }
like $!.message, /'assignment to &ANON_VAR_7;'/,
    'a nested block continues the unit numbering';
try { my & = 2 }
like $!.message, /'assignment to &ANON_VAR_10;'/, 'a standalone callable';
my $ = 1;
try { my ($a, &) = 1, 2 }
like $!.message, /'assignment to &ANON_VAR_13;'/, 'after a standalone declaration';

my (&, &) = {1}, {2};
is ANON_VAR_14(), 1, 'first callable has its own binding';
is &ANON_VAR_15(), 2, 'second callable has its own binding';
my (&__ANON_CODE__, &) = {3}, {4};
is __ANON_CODE__(), 3, 'a written name resembling the parser placeholder is independent';

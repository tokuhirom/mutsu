use v6;
use Test;

# Declarations that rakudo refuses while compiling.

plan 21;

sub refused($code, $type, $message, $what) {
    my $error;
    try { EVAL $code; CATCH { default { $error = $_ } } }
    ok $error.defined && $error.^name.starts-with($type), "$what: $type";
    like $error ?? $error.message !! '', $message, "$what: the message";
}

refused 'my enum $foo <a b c>', 'X::Comp::NYI', /'Variable case of enums'/, 'an enum with a sigil';
refused 'enum $foo <a b c>', 'X::Comp::NYI', /'Variable case of enums'/, 'also without `my`';
refused 'my int %h', 'X::Comp::NYI', /'native value types for hashes'/, 'a hash of a native type';
refused 'my %h of int', 'X::Comp::NYI', /'native value types for hashes'/, 'the same with `of`';
refused 'my int %h{Str}', 'X::Comp::NYI', /'native value types for hashes'/, 'the same with a key type';
refused 'my $x = "a"; class ::($x) { }', 'X', /'not compile-time known'/, 'a class named by a variable';
refused 'class HasList { has ($.a, $.b) = 1, 2 }', 'X', /"Cannot assign to a list of 'has'"/, 'a list of attributes';
refused 'my %h{5}', 'X', /'Invalid hash shape'/, 'a value as a key type';
refused 'subset NativeSub of int', 'X', /'Subsets of native types'/, 'a subset of a native type';

lives-ok { EVAL 'my %h is Hash[int]; 1' }, '`is Hash[int]` is accepted';
lives-ok { EVAL 'my ($a is required) = 1; 1' }, '`is required` in a declared list';
is EVAL('class ::("With" ~ "Name") { }; ::("WithName").^name'), 'WithName', 'a name known at compile time';

use Test;

# A type declared inside an expression is known behind it, and in its own body.

plan 14;

my $a = class InExpr { method m { do if InExpr { 7 } else { 8 } } };
is (do if InExpr { 1 } else { 2 }), 2, 'a class in front of a block';
is $a.new.m, 8, 'and in its own body';
ok InExpr.new ~~ InExpr, 'behind a smartmatch';
is (do given InExpr.new { when InExpr { 3 } }), 3, 'as a matcher';

my @types = (class First { }, class S { });
is (do for First, S { .^name }), <First S>, 'two classes in a list';
is (S.new ~~ S ?? 'yes' !! 'no'), 'yes', 'one named like a quote';

my $g = grammar Gr { token TOP { a } };
is (do if Gr { 4 } else { 5 }), 5, 'a grammar';

my $n = class In::Side { };
is (do if In::Side { 4 } else { 5 }), 5, 'a qualified name';

my $s = subset Plain;
is $s.^name, 'Plain', 'a subset without a clause';
my $e = subset Marked of Int is export;
is $e.^name, 'Marked', 'a trait behind the base type';
is (my subset Inner of Int; 3).elems, 2, 'a statement behind a lexical one';
my $l = my subset Lex of Int;
is (do if Lex { 1 } else { 2 }), 2, 'a lexical one in front of a block';
is (anon subset Hidden).^name, 'Hidden', 'an anonymous one keeps its name';

throws-like 'my $r = anon class Q { }; if Q { }', X::Syntax::Missing,
    'the name of an anonymous class is not installed';

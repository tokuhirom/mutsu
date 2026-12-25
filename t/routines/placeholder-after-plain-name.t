use v6;
use Test;

# A placeholder declares its plain name from where it is written. A use of that
# name before it in the same block is an outer variable's, or nobody's.

plan 26;

sub refused(Str $code, $type, Str $what) {
    throws-like { EVAL $code }, $type, $what;
}

# Nothing declares the plain name.
refused '{ say @a; @^a }([1])', X::Undeclared, '@a before @^a';
refused '{ if 1 { say @a }; @^a }([1])', X::Undeclared, 'in an inner block';
refused 'sub f { say $a; $^a }', X::Undeclared, 'in a sub';
refused '{ say $a; $:a }(:a(1))', X::Undeclared, '$a before $:a';

# An outer variable of that name.
my $n = X::Placeholder::NonPlaceholder;
refused 'my $a = 5; { say $a; $^a }(1)', $n, 'outer $a before $^a';
refused 'my $a = 5; { say "$a"; $^a }(1)', $n, 'interpolated in a string';
refused 'my $a = 5; { say "x" ~~ /$a/; $^a }(1)', $n, 'interpolated in a regex';
refused 'my $a = 5; my &f = sub { say $a; $^a }', $n, 'in an anonymous sub';

# The block has declared the name itself.
refused '{ my $a; say $^a }(1)', X::Redeclaration, 'my $a before $^a';
refused '{ my @a; say @^a }([1])', X::Redeclaration, 'my @a before @^a';
refused '{ my $a; $:a }(:a(1))', X::Redeclaration, 'my $a before $:a';

# What is no such use.
is { $^a + $a }(2), 4, 'the plain name after the placeholder';
is { say $^a if 0; $a }(2), 2, 'after a modified statement';
is { "x" ~~ /$^a/; $a }("x"), "x", 'after a placeholder in a regex';
is (EVAL 'my $a = 5; { my $z = { $^a }(1); $a }()'), 5, 'the placeholder of an inner block';
is (EVAL 'my $a = 5; { my $a = 3; { $^a }(2) }()'), 2, 'an inner block and an own declaration';
is (EVAL '{ my @r = (-> $a, $b { "$a/$b" } for 1, 2, 3, 4); $^c ~ @r }(0)'), "01/2 3/4",
    'the parameters of a pointy block before a modifier';
is (EVAL 'my $a = 5; { "x" ~~ /a ** {$a}/; my $a = 3; $a }()'), 3,
    'the block of a quantifier uses no name of the block around it';

# A regex uses the outer variable it interpolates.
my $o = X::Redeclaration::Outer;
refused 'my $a = 5; { "x" ~~ /$a/; my $a = 3 }()', $o, 'my $a after /$a/';
refused 'my @a = 5; { "x" ~~ /@a/; my @a = 3 }()', $o, 'my @a after /@a/';
refused 'my $a = 5; { "x" ~~ /<$a>/; my $a = 3 }()', $o, 'my $a after /<$a>/';

# Code variables.
refused 'my &a = {5}; { say &a; &^a }({1})', $n, '&a before &^a';
refused '{ my &a = {1}; &^a }({1})', X::Redeclaration, 'my &a before &^a';
refused '{ $^a; my &f = { $b; $^b } }(1)', X::Undeclared, 'in a closure';
lives-ok { EVAL 'my $a = 5; { my $f = -> $a { $a }; $^a }(1)' }, 'an inner parameter';
lives-ok { EVAL '{ $^a; { $a }() }(1)' }, 'a use in an inner block after it';

# Refused variable declarations are reported as in Rakudo

`$!.message` of several syntax errors began with the name of the exception's
class (`X::Syntax::Missing: Missing initializer …`), and the errors pointed at
the start of the statement. The refusals of `my $1`, `my $<a>`, `my $!x`,
`my @a(3)`, `my foo = 1`, `my Int ($a, Str $b)`, `role R[Foo] { }`,
`loop (1;2) { }` and `constant $x;` now have Rakudo's text and place.

Declarations that were accepted or called "Two terms in a row" are refused for
what they are: `my @0`, `class A { has $1 }`, `my %<a> = 1`, `my $a(3)`,
`my $a[3]`, `my @a{3}`, `my $a<b>`, `my ($a, $0)` and `my Int ($a, Int $b)`.

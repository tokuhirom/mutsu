use v6;
use Test;

# A variable of a block inside a class, role or module body ends with the
# block: a use after it is refused when the unit is compiled.

plan 11;

for 'class C { { my $r = 1 }; say $r }',
    'class C { if 1 { my $r = 1 }; say $r }',
    'class C { for 1 { my $r = 1 }; method m { $r } }',
    'class C { { my @r = 1 }; say @r }',
    'class C { { my $r = 1 }; has $.z = $r }',
    'role R { { my $r = 1 }; say $r }',
    'module M { { my $r = 1 }; say $r }',
    'class C { method m { { my $r = 1 }; $r } }' {
    throws-like $_, X::Undeclared, $_;
}

{
    my @seen;
    class Declared { my $r = 1; { my $r = 2 }; @seen.push($r) }
    is-deeply @seen, [1], "the body's own variable is not the block's";
    role Late { method m { $*later } }
    class Uses does Late { }
    my $*later = 5;
    is Uses.m, 5, 'a dynamic variable is looked up when it is read';
    class Attr { has $.a = 1; has $.b = $!a + 1 }
    is Attr.new.b, 2, 'an attribute is no undeclared variable';
}

use Test;

# `$!a` in a method that belongs to no class, role or grammar.

plan 7;

dies-ok { EVAL 'my method m { $!a = 1 }' }, 'my method at the top level';
dies-ok { EVAL 'my $m = method { $!a }' }, 'an anonymous method';
dies-ok { EVAL 'class A { has $!a = 5 }; A.^add_method("m", method { $!a = 1 })' },
    'a method handed to .^add_method';
throws-like 'module M { my method m { $!a = 1 } }', X::Attribute::Package,
    'in a module', name => '$!a';
throws-like 'package P { my method m { $!a } }', X::Attribute::Package, 'in a package';

class B {
    has $!a = 5;
    method nested { my $m = method { $!a }; self.$m }
}
is B.new.nested, 5, 'a method inside a method of a class reads the attribute';
throws-like 'role R { method m { $!a } }', X::Attribute::Undeclared, 'in a role without it';

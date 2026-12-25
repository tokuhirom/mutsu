use v6;
use Test;

# What the composition of a role refuses, and with which exception (#23190).

plan 19;

my role Needs { multi method m(Int $x) { ... } }

sub refused($what, $desc, &code, :$message!, :$comp) {
    my $ex;
    { code(); CATCH { default { $ex = $_ } } }
    isa-ok $ex, $what, "$desc: the exception";
    is $ex.message, $message, "$desc: the message";
    is so($ex ~~ X::Comp), so($comp), "$desc: a compile error?";
}

# A required multi, in a mixin.
refused X::Role::Unimplemented::Multi, 'a mixin into an Int', { 3 but Needs },
    message => q[Multi method 'm' with signature :(Int+{Needs} $:: Int $x, *%_) must be implemented by Int+{Needs} because it is required by a role];

my class HasOnly { method m(Int $x) { 7 } }
dies-ok { HasOnly.new but Needs }, 'a method of the value does not implement it';

my role Gives { multi method m(Int $x) { 4 } }
is (3 but (Needs, Gives)).m(3), 4, 'another role of the mixin does';

# ... and in a class.
refused X::Role::Unimplemented::Multi, 'a class', :comp,
    { EVAL 'role N1 { multi method m(Int $x) { ... } }; class C1 does N1 { }' },
    message => q[Multi method 'm' with signature :(C1 $:: Int $x, *%_) must be implemented by C1 because it is required by a role];

throws-like 'role N2 { multi method m() { ... } }; class P2 { multi method m() { 3 } }; class C2 is P2 does N2 { }',
    X::Role::Unimplemented::Multi, 'an inherited multi does not implement it';
throws-like 'role N3 { multi method x { ... } }; class C3 does N3 { has $.x }',
    X::Role::Unimplemented::Multi, 'nor does an accessor';
is EVAL('role N4 { multi method m(Int $x) { ... } }; class C4 does N4 { multi method m(Int $y) { 5 } }; C4.new.m(1)'),
    5, 'a multi of the class does';

# Other conflicts of a class are compile errors too.
refused X::Role::Unresolved::Method, 'a method of two roles', :comp,
    { EVAL 'role R5 { method m { } }; role S5 { method m { } }; class C5 does R5 does S5 { }' },
    message => "Method 'm' must be resolved by class C5 because it exists in multiple roles (S5, R5)";
refused X::Role::Attribute::Exists, 'an attribute of the class and its role', :comp,
    { EVAL 'role R6 { has $!a }; class C6 does R6 { has $!a }' },
    message => q[Attribute '$!a' already exists in the class 'C6', but a role also wishes to compose it];
throws-like 'role R7 { has $.a }; role S7 { has $.a }; class C7 does R7 does S7 { }', X::Comp,
    'an attribute of two roles';
throws-like 'role R8 { has $.a }; role S8 { has $.a }; class C8 does R8 does S8 { }',
    X::Role::Attribute::Conflicts, '... of its own type';

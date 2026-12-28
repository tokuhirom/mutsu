use Test;

# An attribute its class does not declare, an unknown parent, role or trusted
# type stop the compilation, whether or not the class is reached (#24056).

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($out, $err, $proc.exitcode)
}

my @refused =
    'an undeclared attribute',
        'class A { method m { $!nope } }',
        'Attribute $!nope not declared in class A',
    'in an attribute default',
        'class A { has $.y = $!nope }',
        'Attribute $!nope not declared in class A',
    'of another sigil',
        'class A { has @!x; method m { $!x } }',
        'Attribute $!x not declared in class A',
    'a hash beside a scalar of its name',
        'class A { has $.x; method m { %!x } }',
        'Attribute %!x not declared in class A',
    'in an attributive parameter',
        'class A { method m(:$!nope) { } }',
        'Attribute $!nope not declared in class A',
    'under let',
        'class A { method m { let $!nope = 1 } }',
        'Attribute $!nope not declared in class A',
    'in a try block',
        'class A { method m { try { $!nope } } }',
        'Attribute $!nope not declared in class A',
    'in a lexical method',
        'class A { my method m { $!nope } }',
        'Attribute $!nope not declared in class A',
    'an attribute of the parent',
        'class P { has $!a }; class A is P { method m { $!a } }',
        'Attribute $!a not declared in class A',
    'an attribute of the outer class',
        'class A { has $!a; class B { method m { $!a } } }',
        'Attribute $!a not declared in class A::B',
    'in a role',
        'role R { method m { $!a } }',
        'Attribute $!a not declared in role R',
    'in a role, for a role it does',
        'role P { has $!a }; role R does P { method m { $!a } }',
        'Attribute $!a not declared in role R',
    'in the default of an attribute of such a role',
        'role P { has $!a }; role R { also does P; has $.b = $!a }',
        'Attribute $!a not declared in role R',
    'in a grammar',
        'grammar G { method m { $!nope } }',
        'Attribute $!nope not declared in grammar G',
    'in an augmented class',
        'use MONKEY-TYPING; class A { has $!a }; augment class A { method m { $!b } }',
        'Attribute $!b not declared in class A',
    'an attribute in the class body',
        'class A { has $.a; $!a }',
        q[Variable $!a used where no 'self' is available],
    'an unknown parent that is not reached',
        'if 0 { class A is Nope { } }',
        q['A' cannot inherit from 'Nope' because it is unknown.],
    'a parent declared later',
        'class B is A { }; class A { }',
        q['B' cannot inherit from 'A' because it is unknown.],
    'also is',
        'class A { also is Nope }',
        q['A' cannot inherit from 'Nope' because it is unknown.],
    'an unknown parent of a role',
        'role A is Nope { }',
        q['A' cannot inherit from 'Nope' because it is unknown.],
    'also does',
        'class A { also does Nope }',
        q[Invalid typename 'Nope'],
    'an unknown role of a role',
        'role A does Nope { }',
        q[Invalid typename 'Nope'],
    'an unknown trusted type',
        'class A { trusts B }',
        q[Type 'B' is not declared],
    'a trusted type declared later',
        'class A { trusts B }; class B { }',
        q[Type 'B' is not declared];

my @accepted =
    'an attribute declared below its use',
        'class A { method m { $!a }; has $!a }',
    'an attribute without a twigil',
        'class A { has $a; method m { $!a; $a } }',
    'a list of attributes',
        'class A { has ($.a, $!b); method m { $!b } }',
    'an attribute of a composed role',
        'role R[::T] { has T $!a }; class A does R[Int] { method n { $!a } }',
    'an attribute the augment declares',
        'use MONKEY-TYPING; class A { }; augment class A { has $!b; method m { $!b } }',
    'a stubbed parent and trusted type',
        'class P { ... }; class A { trusts P }; class P { }',
    'a trait the unit handles',
        'multi trait_mod:<is>(Mu:U $type, :$marked!) { }; class A is marked { }',
    'a parent the class body declares',
        'class A { class In { }; also is In }',
    'an attribute of a role of the setting',
        'class A does Enumeration { method m { $!key } }',
    'a hidden role',
        'role R is hidden { }; role S hides Int { }';

plan @refused / 3 * 2 + @accepted / 2;

for @refused -> $name, $code, $message {
    my ($out, $err) = run-code('say "ran"; ' ~ $code);
    is $out, '', "$name: nothing ran";
    ok $err.contains($message), "$name: the message" or diag $err;
}

for @accepted -> $name, $code {
    my ($out, $err) = run-code($code ~ '; say "ran"');
    is $out, "ran\n", "$name is accepted" or diag $err;
}

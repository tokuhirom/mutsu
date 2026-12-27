use Test;

# A package takes its name in a scope as a type does, and so does the outermost
# package of a qualified name (#25116).

plan 44;

sub refusal($code) {
    try EVAL $code;
    $!
}

# A refused EVAL can leave names behind, so each has its own.
my $n = 0;
for 'my \NAME = 1; package NAME { }', 'package NAME { }; my \NAME = 1', 'my \NAME = 1; my package NAME { }',
    'my \NAME = 1; class NAME::y { }', 'class NAME::y { }; my \NAME = 1', 'my \NAME = 1; module NAME::y { }',
    'my \NAME = 1; enum NAME::y <a b>', 'my \NAME = 1; subset NAME::y of Int', 'class NAME::y { }; constant NAME = 1',
    'package NAME { }; constant NAME = 1', 'package NAME { }; NAME: for 1 { }',
    'class NAME { }; package NAME { }', 'role NAME { }; package NAME { }' -> $code {
    my $name = "p{$n++}";
    like refusal($code.subst('NAME', $name, :g)).?message, /"Redeclaration of symbol '$name'"/, $code;
}

for 'package NAME { }; class NAME { }', 'constant NAME = 1; class NAME::y { }',
    'my \NAME = 1; { class NAME::y { } }', 'class NAME::y { }; class NAME { }',
    'class NAME::y { }; my \y = 1', 'package NAME { }; package NAME { }',
    'sub f(\NAME) { class NAME::y { } }', 'unit package NAME; my \NAME = 1',
    'unit module NAME::y; my \NAME = 1', 'class Int::NAME { }; my \Int = 1' -> $code {
    my $name = "p{$n++}";
    lives-ok { EVAL $code.subst('NAME', $name, :g) }, $code;
}

# The place is where the scope starts.
for 'sub ' => 'f { my \NAME = 1; class NAME { } }', 'class A1 ' => '{ my \NAME = 1; class NAME { } }',
    'if 1 ' => '{ my \NAME = 1; class NAME { } }', 'if 1 { } else ' => '{ my \NAME = 1; class NAME { } }',
    'my $s = sub ' => '{ my \NAME = 1; class NAME { } }', 'my $s = ' => '-> $a { my \NAME = 1; class NAME { } }',
    'if 1 ' => '-> $a { my \NAME = 1; package NAME { } }',
    'class A2 { method ' => 'm { my \NAME = 1; class NAME { } } }',
    'unit module A3; ' => 'my \NAME = 1; class NAME { }' -> $code {
    my $name = "p{$n++}";
    my $e = refusal($code.key ~ $code.value.subst('NAME', $name, :g));
    is $e.?pre, $code.key, $code.key ~ '⏏' ~ $code.value;
}

# An infix behind a declaration with nothing behind it.
for 'enum E1 <a b> does', 'class E2 { } does', 'role E3 { } and', 'class E4 { } +' -> $code {
    my $e = refusal("$code; 1");
    is $e.?message, 'Missing required term after infix', $code;
}

# What is no parameter.
for 'sub f(-' => '> $x) { }', 'sub f(' => '. $x) { }', 'my $s = sub (-' => '> $x) { }',
    'class B1 { method m(-' => '> $x) { } }' -> $code {
    my $e = refusal($code.key ~ $code.value);
    is-deeply ($e.?message, $e.?pre), ('Missing block', $code.key), $code.key ~ '⏏' ~ $code.value;
}
is refusal('sub f($x, -> $y) { }').?message, 'Malformed parameter', 'behind a comma';
is refusal('sub f($x; -> $y) { }').?message, 'Malformed parameter', 'behind a semicolon';
is refusal('sub f($x --> ) { }').?message, 'Malformed return value', 'an arrow with nothing behind it';
is refusal('my $s = :(-->)').?message, 'Malformed return value', 'in a signature';

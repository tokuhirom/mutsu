use Test;

# What rakudo says about a declarator or a modifier that lacks its operand
# (#24595).

sub refused(Str $code, Str $message, Str $pre?) {
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    $error = $error.panic // $error.sorrows[0] if $error ~~ X::Comp::Group;
    is $error.?message.?lines.?head, $message, "'$code'";
    is $error.pre.lines.tail, $pre, '... its place' with $pre;
}

refused 'say 1 if;', "Whitespace required after keyword 'if'";
refused 'say 1 if ;', "Missing expression for 'if' statement modifier";
refused 'say 1 for ;', "Missing expression for 'for' statement modifier";
refused 'class 3 { }', 'Unable to parse class definition';
refused 'role 3 { }', 'Unable to parse role definition';
refused 'subset 3;', 'Malformed subset';
refused 'token 3 { }', 'Malformed token';
refused 'sub 3 { }', 'Missing block';
refused 'my class 3 { }', 'Unable to parse class definition';
refused 'enum A;', 'An enum must supply an expression using <>, «», or ()';
refused 'class A; say 1',
    "Semicolon form of 'class' without 'unit' is illegal. You probably want to use 'unit class'";
refused 'grammar A; say 1',
    "Semicolon form of 'grammar' without 'unit' is illegal. You probably want to use 'unit grammar'";
refused 'say 1   2', 'Two terms in a row', 'say 1';

# A name cannot start with an operator or a bracket (#24620).
refused 'class -1 { }', 'Unable to parse class definition';
refused 'class [1] { }', 'Unable to parse class definition';
refused 'class (1) { }', 'Unable to parse class definition';
refused 'enum -1;', 'An enum must supply an expression using <>, «», or ()';
refused 'sub -1;', 'Missing block', 'sub';
refused 'token t;', 'Malformed token', 'token ';
refused 'rule r;', 'Malformed rule', 'rule ';
refused 'my token t(1);', 'Malformed token', 'my token ';
refused 'token (1);', 'Malformed token', 'token ';

# `is` and `does` without a name.
refused 'class A is;', 'Invalid name', 'class A is';
refused 'class A is { }', 'Invalid name', 'class A is';
refused 'role A is { }', 'Invalid name', 'role A is';
refused 'grammar A is { }', 'Invalid name', 'grammar A is';
refused 'sub f is { }', 'Invalid name', 'sub f is';
refused 'sub f($x is) { }', 'Invalid name', 'sub f($x is';
refused 'my $x is = 3;', 'Invalid name', 'my $x is';
refused 'my ($a, $b) is = 3;', 'Invalid name', 'my ($a, $b) is';
refused 'class A { has $.x is = 3 }', 'Invalid name', 'class A { has $.x is';
refused 'constant X is = 3;', 'Invalid name', 'constant X is';
refused 'enum E is <a b>;', 'Invalid name', 'enum E is';
refused 'class A does { }', 'Malformed trait', 'class A does';
refused 'role A does { }', 'Malformed trait', 'role A does';
refused 'grammar A does { }', 'Malformed trait', 'grammar A does';

# The block form is the only one after another package was declared.
for 'class C1 { }', 'my $c = class { }', 'module M1 { }', 'sub f { class C2 { } }' -> $before {
    refused "$before; class B; 1",
        'Too late for unit-scoped class definition;',
        "$before; class B;";
}
for 'enum E <a>', 'subset S of Int', 'sub f { }' -> $before {
    refused "$before; class B; 1",
        "Semicolon form of 'class' without 'unit' is illegal. You probably want to use 'unit class'",
        "$before; class B;";
}
refused 'unit class 3;', 'Unable to parse class definition', 'unit class';
refused 'unit class A', 'Unable to parse class definition';
refused 'enum;', "Whitespace required after keyword 'enum'", 'enum';

is EVAL('enum (A1 => 1); A1.value'), 1, 'an anonymous enum';
is EVAL('class { method m { 3 } }.new.m'), 3, 'an anonymous class';
is EVAL('my $if = 2; $if if 1'), 2, 'a variable named like a modifier';

done-testing;

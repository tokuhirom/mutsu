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

is EVAL('enum (A1 => 1); A1.value'), 1, 'an anonymous enum';
is EVAL('class { method m { 3 } }.new.m'), 3, 'an anonymous class';
is EVAL('my $if = 2; $if if 1'), 2, 'a variable named like a modifier';

done-testing;

use v6;
use Test;

# A declaration rakudo cannot read is refused when the program is compiled,
# with the error of the construct and not a parse error at large.

plan 44;

sub refused($code, $class, $message, *%attributes) {
    throws-like 'if 0 { ' ~ $code ~ "\n}; 1", $class, message => $message, |%attributes,
        "refused: $code";
}

# A variable of a list has the twigils of a variable on its own.
for <my our state> -> $scope {
    refused "$scope (\$a, \$!x)", X::Syntax::Variable::Twigil,
        "Cannot use a '!' twigil on a '$scope \$!x' variable.", :$scope, name => '$!x', twigil => '!';
}
refused 'my (@!x, $b) = 1, 2', X::Syntax::Variable::Twigil, /"my @!x"/;
refused 'my ($a, ($!x)) = 1, 2', X::Syntax::Variable::Twigil, /'my $!x'/;
refused 'my (:$!x) := \(:x)', X::Syntax::Variable::Twigil, /'my $!x'/;
refused 'my ($a, $^x)', X::Parameter::Placeholder, /'not allowed in'/;
lives-ok { EVAL 'my ($a, $*x, $?) = 1, 2, 3; die unless $*x == 2' }, 'a dynamic variable in a list';

# An attribute needs a name.
for '$.0', '@.1', 'Int $.1a', '$', '@' {
    refused "class A \{ has $_ }", X::Comp::AdHoc,
        "Cannot declare an anonymous 'has' scoped variable";
}
refused 'class A { has $!0 }', X::Syntax::Confused, /'Two terms in a row'/;
refused 'class A { has ($.a, $.0) }', X::Syntax::Malformed, 'Malformed parameter';
refused 'class A { has ($.a, $!0) }', X::Syntax::Malformed, 'Malformed parameter';
refused 'class A { has ($a, $) }', X::Declaration::Scope,
    "Cannot use 'has' with variable declaration", scope => 'has', declaration => 'variable';
refused 'class A { has 3 }', X::Syntax::Malformed, 'Malformed has', what => 'has';
refused 'class A { has Int 3 }', X::Syntax::Malformed, 'Malformed has';
refused 'class A { has Int; }', X::Syntax::Malformed,
    'Malformed has (did you forget a variable after type?)';
refused 'class A { has foo = 3 }', X::Syntax::Malformed,
    'Malformed has (did you mean to declare a sigilless \foo or $foo?)';

# A declarator with no variable.
refused 'my Int;', X::Syntax::Malformed, 'Malformed my (did you forget a variable after type?)',
    what => 'my (did you forget a variable after type?)';
refused 'my Int if 1', X::Syntax::Malformed, 'Malformed my (did you forget a variable after type?)';
refused 'my Int = 3', X::Syntax::Malformed, 'Malformed my';
refused 'my Int 3', X::Syntax::Malformed, 'Malformed my';
refused 'my Int bar = 3', X::Syntax::Malformed,
    'Malformed my (did you mean to declare a sigilless \bar or $bar?)';
refused 'my foo = 3', X::Syntax::Malformed,
    'Malformed my (did you mean to declare a sigilless \foo or $foo?)';
refused 'my Int(3)', X::Comp::FailGoal, /'Unable to parse expression in typename'/;
for 'my foo-bar(3)' => 'foo-bar', 'my foo 3' => 'foo', 'my foo::bar = 1' => 'foo::bar',
    'class A { has foo-bar(3) }' => 'foo-bar'
{
    my $type = .value;
    refused .key, X::Comp::Group, /"Type '$type' is not declared"/,
        panic => { $_ ~~ X::Syntax::Malformed }, sorrows => { .[0] ~~ X::Undeclared };
}

# A package with more than a name and traits ahead of its block.
for 'class does R { }' => 'class', 'class A B { }' => 'class', 'role Q B { }' => 'role',
    'grammar is Int { }' => 'grammar', 'module A B { }' => 'module', 'package does R { }' => 'package'
{
    refused .key, X::Comp::AdHoc, "Unable to parse {.value} definition";
}
is EVAL('class does { }; does.^name'), 'does', 'a class can be named after a trait word';

# A constant with no value.
refused 'constant X = ;', X::Syntax::Malformed, 'Malformed initializer', what => 'initializer';
refused 'constant $x = ;', X::Syntax::Malformed, 'Malformed initializer';
refused 'constant X := ;', X::Syntax::Malformed, 'Malformed binding', what => 'binding';
refused 'constant X .= ;', X::Syntax::Malformed, 'Malformed mutator method call';
refused 'my constant X = ;', X::Syntax::Malformed, 'Malformed initializer';

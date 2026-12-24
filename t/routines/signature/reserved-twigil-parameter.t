use Test;

# A parameter or variable named like a compile-time variable (#23527).

plan 9;

for 'sub a($?XX) { }', 'sub a(@?foo) { }', '-> $?XX { }', '-> $a, $?XX { }', 'for 1 -> $?XX { }' -> $code {
    throws-like $code, X::Comp::Group,
        message => / 'because it' \s 'is' \s 'reserved' .* "Parameters with a '?' twigil" /, $code;
}
throws-like '-> $=x { }', X::Parameter::Twigil, 'the = twigil in a pointy block';
throws-like '-> $^x { }', X::Parameter::Placeholder, 'a placeholder in a pointy block';
throws-like 'my $?foo = 1', X::Syntax::Variable::Twigil,
    message => /^ "Cannot use a '?' twigil on a 'my \$?foo' variable" /, 'my $?foo';
lives-ok { EVAL 'my &b = -> $=5 { }; b(1)' }, 'an anonymous parameter with a default';

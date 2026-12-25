use Test;

# A `$?` variable is not a parameter, one the parser knows the value of
# included (#24249): `sub f($?LINE)` used to take the line number as a literal.

plan 5;

for 'sub a($?LINE) { }', 'sub a(:$?LINE) { }', '-> $?FILE { }', 'sub a($?FOO) { }' -> $code {
    throws-like $code, X::Comp::Group, "$code", message => /"Parameters with a '?' twigil"/;
}

sub line-of($n = $?LINE) { $n }
is line-of, 12, '$?LINE as a default value';

use v6;
use Test;

# The body of a role is generic: an `our` declaration in it, however deep, is
# refused when the program is compiled, not when the role is first run (#24528).

my @refused =
    'enum E <a b>'            => 'enum',
    'our $x'                  => 'variable',
    'our sub f { }'           => 'sub',
    'class C { }'             => 'class',
    'subset S of Int'         => 'subset',
    'constant K = 1'          => 'constant',
    'package P { }'           => 'package',
    'grammar G { }'           => 'grammar',
    'our token t { a }'       => 'token',
    'our regex q { a }'       => 'regex',
    'our method m { }'        => 'method',
    'method m { our $x = 1 }' => 'variable',
    'if 1 { our $x = 1 }'     => 'variable',
;

plan @refused + 2;

my $ran = 0;
for @refused.kv -> $i, (:key($code), :value($what)) {
    throws-like "\$ran++; role OurInRole$i \{ $code }", X::Declaration::OurScopeInRole,
        message => /"Cannot declare our-scoped $what inside of a role"/,
        "role \{ $code }";
}
is $ran, 0, 'no statement ran before the refusal';
lives-ok { EVAL 'role OurOk { my $x; my class C { }; my enum E <a>; method m { } }' },
    'my declarations are fine';

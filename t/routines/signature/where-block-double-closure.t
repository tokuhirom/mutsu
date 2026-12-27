use Test;

# A `where` block whose value is a WhateverCode, or is decided by one, is a
# closure written twice (#24967).

plan 24;

for 'my subset S of Int where {* < 5}',
    'my subset S of Int where ({* < 5})',
    'my $x where {* < 5} = 3',
    'my $x where ({* < 5}) = 3',
    'class C { has $.x where {* < 5} }',
    'class C { has $.x where ({* < 5}) }',
    'my ($a where {* < 5}, $b) = 1, 2',
    'sub ($a where {* < 5}) { }',
    'sub ($a where ({* < 5})) { }',
    'my subset S of Int where {$_ > *}',
    'my subset S of Int where {$_ > 0 and * < 5}',
    'my subset S of Int where {$_ && * < 5}',
    'my subset S of Int where {(* < 5) || $_}',
    'my subset S of Int where {$_ // * < 5}',
    'my subset S of Int where {!(* < 5)}',
    'my subset S of Int where {$_ ?? * < 5 !! 1}' -> $code {
    throws-like $code, X::Syntax::Malformed, what => /closure/, $code;
}

for 'my subset S of Int where * < 5; 3 ~~ S',
    'my subset S of Int where {$_ < 5}; 3 ~~ S',
    'my subset S of Int where {.so}; 3 ~~ S',
    'my subset S where { .grep: * > 2 }; [1, 3] ~~ S',
    'my subset S where { my $n = 1; $_ > $n }; 3 ~~ S',
    'my $x where {$_ < 5} = 3; $x == 3',
    'my ($a where {$_ < 5}, $b) = 1, 2; $b == 2',
    'my subset S of Int where {$_ andthen $_ < 5}; 3 ~~ S' -> $code {
    ok EVAL($code), $code;
}

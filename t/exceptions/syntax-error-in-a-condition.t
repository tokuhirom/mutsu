use Test;

# The condition and the block of a control statement report their own syntax
# errors (#25012).

my @cases =
    'if (1 2) { }'                 => /'Two terms in a row'/,
    'unless (1 2) { }'             => /'Two terms in a row'/,
    'if 1 { } elsif (1 2) { }'     => /'Two terms in a row'/,
    'with 1 { } orwith (1 2) { }'  => /'Two terms in a row'/,
    'do if (1 2) { }'              => /'Two terms in a row'/,
    'if 1 + (1 2) { }'             => /'Two terms in a row'/,
    'sub f($x) { }; if f((1 2)) { }' => /'Two terms in a row'/,
    'if (1 +) { }'                 => /'Missing required term after infix'/,
    'if 1 { } elsif (1 +) { }'     => /'Missing required term after infix'/,
    'if 1 ?? 3 or 4 !! 5 { }'      => /'too loose'/,
    'given 1 { (1 2) }'            => /'Two terms in a row'/,
    'given 1 { say 1 +; }'         => /'Missing required term after infix'/,
    'given 1 { when 1 { (1 2) } }' => /'Two terms in a row'/,
    'given 1 { default { (1 2) } }' => /'Two terms in a row'/,
    'with 1 { (1 2) }'             => /'Two terms in a row'/,
    'with 1 { } else { (1 2) }'    => /'Two terms in a row'/,
    'for 1 { (1 2) }'              => /'Two terms in a row'/,
    'while 1 { (1 2) }'            => /'Two terms in a row'/,
    'with 1 { say 1 +; }'          => /'Missing required term after infix'/,
    'react { whenever 1 { (1 2) } }' => /'Two terms in a row'/,
    'my $x = do with 1 { (1 2) }'  => /'Two terms in a row'/,
    'my $x = (given 1 { (1 2) })'  => /'Two terms in a row'/;

plan @cases + 2;

for @cases {
    throws-like .key, X::Comp, message => .value, .key;
}
is (EVAL 'if (1, 2) { 3 }'), 3, 'a list in parentheses';
is (EVAL 'my %h = a => 1; if %h<a> { 4 }'), 4, 'a subscript before the block';

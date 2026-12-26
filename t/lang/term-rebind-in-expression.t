use v6;
use Test;

# `:=` to a sigilless term, a constant or a type is refused while compiling,
# inside an expression as in a statement (#24375).

my @refused =
    'my \t = 5; say((t := 2))',
    'my \t = 5; say(t := 2)',
    'my \t = 5; t := 2',
    'my \t = 5; my $x = (t := 2)',
    'my \t = 5; my $x = t := 2;',
    'my \t = 5; [t := 2]',
    'my \t = 5; if (t := 2) { }',
    'my \t = 5; say 1, t := 2',
    'constant K = 4; say(K := 2)',
    'say((Int := 2))',
    'say(Int := 2)';

plan @refused + 3;

for @refused -> $code {
    throws-like $code, X::Bind::Rebind, $code;
}

my \t = my $z = 5;
is (t = 2), 2, 'an assignment to a term of a container works';
is $z, 2, 'and reaches the variable';
my $x;
ok ($x := 2) == 2, 'a variable is bound';

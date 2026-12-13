use Test;

# A named role with a trait, used as a term with a trailing postfix
# (`my role R is tr { ... }.new: ...`), parses in statement position (#22065).

plan 8;

my @seen;
multi sub trait_mod:<is>(Mu \T, :$tr!) { @seen.push: T.^name }

my $a = my role R1 is tr { has $.a }.new: a => 3;
is $a.a, 3, 'my role with a trait, then .new: args';
ok @seen.grep('R1'), 'the trait was applied to the my role';

is role R2 is tr { has $.b }.new(b => 4).b, 4, 'role with a trait, then .new(...)';
ok @seen.grep('R2'), 'the trait was applied to the role term';

my $o = role R3 does R1 { method m { 6 } }.new(a => 1);
is $o.m ~ $o.a, '61', 'a role term keeps its does clause';

is role R4 { }.^name, 'R4', 'a role term without traits still works';

{
    is my role R5 { method q { 9 } }.new.q, 9, 'a my role term inside a block';
}
ok ::('R5') ~~ Failure, 'a my role term is lexical to its block';

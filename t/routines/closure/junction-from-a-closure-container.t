use Test;

# A closure whose value is a variable holding a junction hands back a value
# that autothreads (#23234).

plan 9;

my $x = 1 | 2;
my &f = { $x };
ok f() == 2, '== on the left';
ok 2 == f(), '== on the right';
nok f() == 3, 'no eigenstate matches';
ok f() eq '2', 'eq';
ok f() < 2, '<';
ok (f() + 1) == 3, 'arithmetic threads';
isa-ok f() + 1, Junction, 'and yields a junction';

my &g = -> $a { $a };
ok g(1 | 2) == 2, 'a pointy block that answers its parameter';
ok f() == g(2), 'against a plain value from a closure';

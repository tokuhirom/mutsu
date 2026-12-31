use Test;

plan 16;

# Two subs that read alike are two declarations: each sees the names of the
# scope it is written in.

my $v = 1;
sub plus { $v + 1 }
{
    my $v = 5;
    sub plus { $v + 1 }
    is plus, 6, 'the variable of the block';
    $v = 7;
    is plus, 8, 'after a write';
}
is plus, 2, 'the outer sub reads the outer variable';

constant C = 1;
sub constant-plus { C + 1 }
{
    constant C = 5;
    sub constant-plus { C + 1 }
    is constant-plus, 6, 'a constant of the block';
}
is constant-plus, 2, 'and the outer one';

sub inner { 'outer' }
sub calls { inner }
{
    sub inner { 'block' }
    sub calls { inner }
    is calls, 'block', 'a sub of the block';
}
is calls, 'outer', 'and the outer one';

my class A { method m { 'outer' } }
sub makes { A.new.m }
{
    my class A { method m { 'block' } }
    sub makes { A.new.m }
    is makes, 'block', 'a class of the block';
}
is makes, 'outer', 'and the outer one';

sub infix:<+++>($, $) { 'outer' }
sub operates { 1 +++ 2 }
if True {
    sub infix:<+++>($, $) { 'block' }
    sub operates { 1 +++ 2 }
    is operates, 'block', 'an operator of the block';
}
is operates, 'outer', 'and the outer one';

my @seen;
for ^2 -> $v {
    sub plus { $v + 1 }
    @seen.push: plus;
}
is @seen, '1 2', 'in a loop, per pass';
is plus, 2, 'the outer sub after it';

sub values { my $v = 3; sub plus { $v + 1 }; plus }
is values, 4, 'in a routine';
is plus, 2, 'and after it';

my $kept = do { my $v = 20; sub plus { $v + 1 }; &plus };
is $kept(), 21, 'kept after its block';

use Test;

plan 31;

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

# Leaving a block without a name brings the outer sub back.
{
    my $seen = (sub { my $v = 30; sub plus { $v + 1 }; plus })();
    is $seen, 31, 'in an anonymous sub';
    is plus, 2, 'and after it';
}
{
    my &a = sub ($v) { sub plus { $v + 1 }; plus };
    is a(40), 41, 'in an anonymous sub in a variable';
    is plus, 2, 'and after it';
}
is (5, 6).map(sub ($v) { sub plus { $v + 1 }; plus }).join(' '), '6 7', 'in the sub of a map';
is plus, 2, 'and after it';
{
    my $m = method ($v:) { sub plus { $v + 1 }; plus };
    is 50.$m, 51, 'in an anonymous method';
    is plus, 2, 'and after it';
}
sub with-subset { my subset Small of Int where * < 100; my $v = 60; sub plus { $v + 1 }; plus }
is with-subset, 61, 'in a sub that declares a subset';
is plus, 2, 'and after it';
{
    my $seen = (sub { sub plus { 'another text' }; plus })();
    is $seen, 'another text', 'a sub of another text in an anonymous sub';
    is plus, 2, 'and after it';
}

# A closure that an anonymous sub returns keeps what its inner sub reads.
sub maker($v) { sub { sub inner { $v }; -> { inner } } }
{
    my $first = maker(3)();
    my $second = maker(4)();
    is $first(), 3, 'a closure over a sub of an anonymous sub';
    is $second(), 4, 'one per call';
}
{
    my @kept;
    for 1, 2 -> $v { @kept.push: sub { sub inner { $v }; -> { inner } } }
    is @kept.map({ $_()() }).join(' '), '1 2', 'one per pass of a loop';
}

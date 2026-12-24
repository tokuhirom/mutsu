use v6;
use Test;

# A closure in the initializer of `my @a := …` sees what the variable is bound
# to, not the container the declaration made first (#23615).

plan 28;

my @names := (1, 2).map({ @names.^name }).list;
is-deeply @names, ('List', 'List'), 'a map over the initializer';

my @taken := gather { take 1; take @taken[0] + 1 }.list;
is-deeply @taken.List, (1, 2), 'a gather reads what it has taken';

my @self := (7, { @self[0] });
is @self[1](), 7, 'a block';

my %h := { a => { %h.keys.sort.List }, b => 1 };
is-deeply %h<a>(), ('a', 'b'), 'a hash';

{
    my @inner := (8, sub { @inner[0] });
    is @inner[1](), 8, 'in a block';
}

sub routine { my @r := (9, { @r[0] }); @r[1]() }
is routine(), 9, 'in a routine';
is routine(), 9, '... and in its next call';

my @seen;
for ^3 { my @loop := ($_, { @loop[0] }); @seen.push: @loop[1] }
is-deeply @seen.map({ $_() }).List, (0, 1, 2), 'each iteration has its own';

is (my @expr := (5, { @expr[0] }))[1](), 5, 'a declaration in an expression';

our @package := (6, { @package[0] });
is @package[1](), 6, 'our';

my @again := (1, { @again.elems });
my &count = @again[1];
@again := (4, 5, 6);
is count(), 3, 'a later bind is seen as well';

my Int @typed := Array[Int].new(1, 2);
is @typed.^name, 'Array[Int]', 'a typed declaration keeps what it is bound to';

# A declarator list declares its variables before the right-hand side runs.
{
    my ($a, $b) := (1, { $a });
    is $b(), 1, 'a bound list';
}
{
    my ($a, @b) := (1, (2, { @b[0] }));
    is @b[1](), 2, 'an array in a bound list';
}
{
    my (:$x, :$y) := \(x => 1, y => { $x });
    is $y(), 1, 'named elements';
}
{
    my (Int $a, $b) := (3, { $a });
    is $b(), 3, 'a typed element of a bound list';
}
{
    my (Int $a, $b) = 4, { $a };
    is $b(), 4, 'a typed element of an assigned list';
}
{
    my (Int:D $a, $b) = 5, 6;
    is $a + $b, 11, 'a definite type needs no default';
}
{
    my $yes = True;
    my $no = False;
    my ($a, $b) := (1, { $a }) if $yes;
    is $b(), 1, 'a bound list under a statement modifier that holds';
    my ($c, $d) := (1, 2) if $no;
    is $c.raku, 'Any', 'and one that does not leaves the default';
    my (:$e) := \(e => 2) if $yes;
    is $e, 2, 'a named element under a modifier that holds';
    my (:$f) := \(f => 2) if $no;
    is $f.raku, 'Any', 'and one that does not';
    my ($g, :$h) := \(2, h => 4) if $yes;
    is "$g $h", '2 4', 'a positional and a named element';
    my ($i, @j) := (1, [2, 3]) with 5;
    is-deeply @j, [2, 3], 'an array element under `with`';
}
{
    my @t := (5,);
    my $a;
    $a := @t[0];
    dies-ok { $a = 3 }, 'a later bind to a value in a List is read-only';
    is ($a := @t[0]), 5, 'the bind as an expression';
    dies-ok { $a = 3 }, 'is read-only too';
    my $x = 1;
    my @u := ($x,);
    $a := @u[0];
    $a = 4;
    is $x, 4, 'a variable in a List is bound itself';
}

use Test;

# A hyper answers a list like the one it walked, below the top level too: an
# array of the same type when that takes the results, and a List otherwise.

plan 23;

my Int @i = 1, 2;
my @a = 1, @i;

is-deeply (@a>>.succ)[1], Array[Int].new(2, 3), 'a nested Array[Int] stays one';
is-deeply (@a>>.Str)[1].List, ('1', '2'), 'results it cannot hold';
is (@a>>.Str)[1].^name, 'List', '... are a List';
is (@a>>.&{ $_ + 1 })[1].^name, 'Array[Int]', 'a hyper call of a block';
is (-«@a)[1].^name, 'Array[Int]', 'a prefix hyper';
is (~«@a)[1].^name, 'List', '... that answers something else';
is ({ x => @i }>>.succ)<x>.^name, 'Array[Int]', 'in a hash';
is ((1, @i)>>.succ)[1].^name, 'Array[Int]', 'in a List';

{
    my Int @s = 1, 2;
    my @b = 1, @s;
    is (@b>>++)[1].^name, 'Array[Int]', 'the old values of a step';
    is-deeply @s, Array[Int].new(2, 3), '... which steps the array';
    my @r = @b>>.succ;
    dies-ok { @r[1][0] = 'x' }, 'the answer keeps checking the type';
}
{
    my num @n = 1e0, 4e0;
    my @b = 1, @n;
    is (@b>>.sqrt)[1].^name, 'array[num]', 'a nested native array stays one';
    is (@b>>.Int)[1].^name, 'List', '... if it can hold the results';
}
{
    my @m[2;2] = (1, 2), (3, 4);
    my @b = 1, @m;
    is-deeply (@b>>.succ)[1].List, (2, 3, 4, 5), 'the leaves of a shaped array';
}

# A prefix hyper walks a nested hash.
{
    my @b = 1, { a => 1 };
    is-deeply (-«@b)[1].Hash, { a => -1 }, 'a prefix hyper over a nested hash';
    my %h = a => 1, b => [1, 2];
    my @c = 1, %h;
    my $x := %h<a>;
    my @r = ++«@c;
    is-deeply %h, { a => 2, b => [2, 3] }, '++« steps it where it is stored';
    is $x, 2, '... in its own containers';
    is-deeply @r[1].Hash, { a => 2, b => [2, 3] }, '... and answers the new values';
    my Int %i = a => 1;
    throws-like { ~«[1, %i] }, X::TypeCheck::Assignment, 'a typed hash refuses other results';
}

# The elements of a Map have no containers.
{
    my $m = Map.new((a => 1));
    dies-ok { ++«[$m,] }, '++« refuses a nested Map';
    is $m<a>, 1, '... which keeps its value';
    dies-ok { --«$m }, '--« refuses a Map';
    is $m<a>, 1, '... too';
}

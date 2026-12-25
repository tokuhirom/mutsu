use Test;

# `my %h is Hash[V]` and `my @a is Array[V]` check what is stored (#23881).

plan 20;

{
    my %h is Hash[Int];
    %h<a> = 1;
    is-deeply %h.of, Int, 'the value type';
    is %h.^name, 'Hash[Int]', 'the type name';
    throws-like { %h<b> = 'x' }, X::TypeCheck::Assignment, 'an element assignment is checked';
    throws-like { %h = c => 'x' }, X::TypeCheck::Assignment, 'a list assignment is checked';
    ok %h ~~ Hash[Int], 'it matches its type';
    %h<n>++;
    is %h<n>, 1, 'autovivification';
}
{
    my %h is Hash[Int] = a => 1, b => 2;
    is %h.values.sum, 3, 'with an initializer';
    throws-like { my %g is Hash[Int] = a => 'x' }, X::TypeCheck::Assignment, 'the initializer is checked';
}
{
    my %h is Hash[Int,Int] = 1 => 2;
    %h{3} = 4;
    is-deeply %h.keys.sort.List, (1, 3), 'the key type keeps the keys';
    is-deeply %h.keyof, Int, '.keyof';
    throws-like { %h{'a'} = 1 }, X::TypeCheck, 'a key is checked';
}
{
    my %h is Hash[Array[Int]];
    %h<a> = Array[Int].new(1);
    is %h<a>[0], 1, 'a parameterized value type';
    throws-like { %h<b> = [1] }, X::TypeCheck::Assignment, 'which is checked';
}
{
    sub f { my %h is Hash[Int]; %h<a>++; %h<a> }
    is (f, f).join(' '), '1 1', 'a fresh hash for each call';
}
{
    my @a is Array[Int] = 1, 2;
    is @a.^name, 'Array[Int]', 'an array';
    throws-like { my @b is Array[Int] = 1, 'x' }, X::TypeCheck::Assignment, 'its initializer is checked';
    my @n is array[int] = 1, 2;
    is @n.^name, 'array[int]', 'a native array';
    @n.push: 3;
    is @n.sum, 6, 'which holds values';
}
throws-like 'my %h is Map[Int]', Exception, message => /'Map cannot be parameterized'/, 'a Map takes no type';
throws-like 'my %h is Hash[Nonesuch]', X::Undeclared::Symbols, 'an undeclared value type';

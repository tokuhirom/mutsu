use Test;

# A block written as a subscript is called with the length of the array, once,
# also when the element is both read and written.

plan 22;

my $calls = 0;
my sub counted(Mu $got, Mu $expected, $name) {
    is-deeply ($got, $calls), ($expected, 1), $name;
    $calls = 0;
}

{ my @a = 1, 2, 3; @a[{ $calls++; 1 }] += 5; counted @a, [1, 7, 3], '+=' }
{ my @a = 1, 2, 3; @a[{ $calls++; $_ - 1 }] += 5; counted @a, [1, 2, 8], 'the block gets the length' }
{ my @a = 1, 2, 3; @a[-> $e { $calls++; $e - 1 }] += 5; counted @a, [1, 2, 8], 'a pointy block' }
{ my @a = 1, 2, 3; @a[{ $calls++; $^e - 1 }] += 5; counted @a, [1, 2, 8], 'a placeholder' }
{ my @a = 1, 2, 3; @a[sub ($e) { $calls++; $e - 1 }] += 5; counted @a, [1, 2, 8], 'an anonymous sub' }
{ my @a = 1, 2, 3; @a[{ $calls++; $_ }] //= 5; counted @a, [1, 2, 3, 5], '//=' }
{ my @a = 1, 2, 3; @a[{ $calls++; 1 }] .= succ; counted @a, [1, 3, 3], '.=' }
{ my @a = 1, 2, 3; (@a[{ $calls++; 1 }] += 5)++; counted @a, [1, 8, 3], '(+=)++' }
{ my @a = 1, 2, 3; (@a[{ $calls++; 1 }] = 5)++; counted @a, [1, 6, 3], '(=)++' }
{ my $r = [1, 2]; $r[{ $calls++; $_ - 1 }] += 5; counted $r, [1, 7], 'an array in a scalar' }
{ my %h = a => [1, 2]; %h<a>[{ $calls++; $_ - 1 }] += 5; counted %h<a>, [1, 7], 'an array in a hash' }
{ my @a = [1, 2], [3, 4]; @a[{ $calls++; $_ - 1 }][0] += 5; counted @a, [[1, 2], [8, 4]], 'an inner subscript' }
{ my @a = [1, 2], [3, 4]; @a[1][{ $calls++; 0 }]++; counted @a, [[1, 2], [4, 4]], '++ of a nested element' }
{
    my $order = '';
    my @a = [1, 2], [3, 4];
    @a[{ $order ~= "a$_"; 1 }][{ $order ~= "b$_"; 0 }]++;
    is $order, 'a2b2', 'nested blocks run once, from left to right';
    is-deeply @a, [[1, 2], [4, 4]], '... and name one element';
}
{ my @a; @a[1][{ $calls++; $_ }] += 5; counted @a[1], [5], 'an array made by the store is empty' }

{
    my @a = 1, 2, 3;
    { temp @a[{ $calls++; 1 }] = 9; counted @a, [1, 9, 3], 'temp' }
    is-deeply @a, [1, 2, 3], '... is restored';
}
{
    my @a = 1, 2, 3;
    { temp @a[{ $calls++; $_ - 1 }] += 5; counted @a, [1, 2, 8], 'temp with +=' }
    is-deeply @a, [1, 2, 3], '... is restored';
}
{
    my @a = [1, 2], [3, 4];
    { temp @a[{ $calls++; 1 }][0] = 9; counted @a, [[1, 2], [9, 4]], 'temp of a nested element' }
    is-deeply @a, [[1, 2], [3, 4]], '... is restored';
}

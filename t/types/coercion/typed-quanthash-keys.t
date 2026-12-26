use Test;

# Every way to name a key of a SetHash[T], BagHash[T] or MixHash[T] checks it,
# as `.new` does.

plan 31;

my $x-for-int = 'Type check failed in binding; expected Int but got Str ("x")';
sub refused(&code, Str $what, Str $message = $x-for-int) {
    throws-like &code, X::TypeCheck::Binding, $what, message => $message;
}

{
    my $s = SetHash[Int].new(1);
    refused { $s.set('x') }, 'SetHash.set';
    refused { $s.set((2, 'x')) }, 'SetHash.set of a list';
    is $s.elems, 2, '... which stores the keys before it';
    refused { $s.unset('x') }, 'SetHash.unset';
    refused { $s<x> = True }, 'SetHash store';
    refused { $s<x>++ }, 'SetHash ++';
    refused { $s<x>:delete }, 'SetHash :delete';
    refused { $s<x> }, 'SetHash read';
    refused { $s.ASSIGN-KEY('x', True) }, 'SetHash.ASSIGN-KEY';
    refused { $s.DELETE-KEY('x') }, 'SetHash.DELETE-KEY';
    $s.set(2);
    $s{3}++;
    is $s.keys.sort, (1, 2, 3), 'a key of the type is stored';
}
{
    my $b = BagHash[Int].new(1);
    refused { $b.add('x') }, 'BagHash.add';
    refused { $b.add((2, 'x')) }, 'BagHash.add of a list';
    refused { $b.remove('x') }, 'BagHash.remove';
    refused { $b<x>++ }, 'BagHash ++';
    refused { $b<x>:delete }, 'BagHash :delete';
    $b.add((1, 2));
    is $b{1, 2}, (2, 2), 'keys of the type are counted';
}
{
    my $m = MixHash[Int].new(1);
    refused { $m<x> = 1.5 }, 'MixHash store';
    refused { $m<x>:delete }, 'MixHash :delete';
}
{
    my %b is BagHash[Int];
    refused { %b = 'x', }, 'an assignment to a typed variable';
    refused { %b.STORE(('x',)) }, 'STORE of it';
    %b = 1, 1, 2;
    is %b{1}, 2, 'and one of the type';
    refused { my %s is SetHash[Int] = 1, 'x' }, 'a declaration';
}
refused { Bag[UInt].new(-1) }, 'a number is named as a number',
    'Type check failed in binding; expected UInt but got Int (-1)';
refused { MixHash[Str].new-from-pairs(1 => 3) }, 'and in .new-from-pairs',
    'Type check failed in binding; expected Str but got Int (1)';
{
    my $s = SetHash[Int()].new('1');
    $s.set('2');
    is $s.elems, 2, 'a coercion type coerces';
    is $s.keys.sort.raku, '(1, 2).Seq', '... the keys';
    my $any = SetHash.new(1);
    $any.set('x');
    $any<y>++;
    is $any.elems, 3, 'an untyped one takes any key';
}

# A Set, Bag or Mix refuses a store or a removal whatever the key is.
{
    my %s := Set[Int()].new(1);
    throws-like { %s<a> = 1 }, X::Assignment::RO, 'a store into a Set[Int()]';
    throws-like { %s<a>:delete }, X::Assignment::RO, 'a removal from it';
    throws-like { %s<a>++ }, X::Str::Numeric, 'an increment reads the key first';
}

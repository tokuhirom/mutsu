use v6;
use Test;

# An `@x is copy` parameter owns its elements, also when the argument is a list
# that holds the containers of the caller's.

plan 19;

my @a = 1, 2, 3;

sub f(@v is copy) { @v[0] = 9; @v[1]++; @v }
for (
    grep    => @a.grep(* > 0),
    values  => @a.values,
    sort    => @a.sort,
    head    => @a.head(3),
    slice   => @a[0, 1, 2],
    list    => (@a[0], @a[1], @a[2]),
    cached  => @a.grep(* > 0).cache,
) -> $p {
    is-deeply f($p.value), [9, 3, 3], "{$p.key}: the copy is written";
    is-deeply @a, [1, 2, 3], "{$p.key}: the caller's array is not" if $p.key ne 'cached';
}

my class A { method m(@v is copy) { @v[0] = 9; @v } }
A.m(@a.sort);
my &block = -> @v is copy { @v[0] = 9 };
block(@a.sort);
sub named(:@v is copy) { @v[0] = 9 }
named(v => @a.sort);
sub defaulted(@v is copy = @a.sort) { @v[0] = 9 }
defaulted();
multi mm(@v is copy) { @v[0] = 9 }
multi mm(Int $x) { }
mm(@a.sort);
is-deeply @a, [1, 2, 3], 'methods, blocks, named and default arguments, multis';

sub one(+@v is copy) { @v[0] = 9; @v }
is-deeply one(@a.sort), [9, 2, 3], '+@v is copy is an Array';
is-deeply @a, [1, 2, 3], 'of its own';

my $x = 1;
f(($x, 2));
is $x, 1, 'a variable in a list keeps its value';

sub raku(@v is copy) { @v.raku }
is raku((1, Nil)), '[1, Any]', 'a Nil becomes the default, as in an assignment';
is raku(((1, 2), {a => 1})), '[(1, 2), {:a(1)}]', 'nested values stay whole';

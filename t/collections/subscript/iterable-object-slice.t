use v6;
use Test;

# An object that is Iterable is the slice of what it iterates when it is used
# as a subscript, unless a `$` holds it (#24303).
plan 35;

class Few is List { }
class Row is Array { }
class Walk does Iterable {
    has @.keys;
    method iterator { @!keys.iterator }
    method Int { 3 }
    method Str { 'a' }
}
sub walk(*@keys) { Walk.new(:@keys) }

my @v = <a b c d>;
my %h = a => 1, b => 2;

is-deeply @v[Few.new(2, 1)], <c b>, 'a List subclass';
is-deeply @v[Few.new(2, 1), 0], (<c b>, 'a'), 'inside a list of subscripts';
{
    my @s := Few.new(2, 1);
    my \s = Few.new(2, 1);
    my $s := Few.new(2, 1);
    is-deeply @v[@s], <c b>, 'bound to an array variable';
    is-deeply @v[s], <c b>, 'sigilless';
    is-deeply @v[$s], <c b>, 'bound to a `$`';
    is-deeply @v[@s]:kv, (2, 'c', 1, 'b'), ':kv';
    is-deeply @v[@s]:exists, (True, True), ':exists';
    is-deeply <a b c d>[@s], <c b>, 'of a List';
    my @w = @v;
    is-deeply (@w[@s]:delete), <c b>, ':delete';
    @w = @v;
    @w[@s] = 8, 9;
    is-deeply @w, ['a', 9, 8, 'd'], 'an assignment';
    my @m = [1, 2], [3, 4];
    my @r := Few.new(1, 0);
    is-deeply @m[@r; 0], (3, 1), 'one dimension of several';
    my @t := Row.new(2, 1);
    is-deeply @v[@t], <c b>, 'an Array subclass';
}
{
    my $s = Few.new(2, 1);
    is @v[$s], 'c', 'in a `$` it is the number of its elements';
    is-deeply @v[$s, 0], <c a>, 'also inside a list';
    is-deeply @v[$s<>], <c b>, 'and a slice without its container';
    is-deeply @v[@$s], <c b>, 'or as a list';
    my $t = Row.new(2, 1);
    is @v[$t], 'c', 'an Array subclass in a `$`';
    sub param($i) { @v[$i] }
    is param(Few.new(2, 1)), 'c', 'a `$` parameter';
    sub params(@i) { @v[@i] }
    is-deeply params(Few.new(2, 1)), <c b>, 'an `@` parameter';
}
{
    is-deeply @v[walk(2, 1)], <c b>, 'a class that does Iterable';
    my $w = walk(2, 1);
    is @v[$w], 'd', 'in a `$` its Int';
}
{
    my @s := Few.new('a', 'b');
    is-deeply %h{Few.new('a', 'b')}, (1, 2), 'a hash slice';
    is-deeply %h{@s}, (1, 2), 'bound to an array variable';
    is-deeply %h{@s}:exists, (True, True), ':exists';
    is-deeply %h{@s}:kv, ('a', 1, 'b', 2), ':kv';
    my %w = %h;
    is-deeply (%w{@s}:delete), (1, 2), ':delete';
    is %w.elems, 0, 'and both are gone';
    %w{@s} = 3, 4;
    is-deeply %w, %(a => 3, b => 4), 'an assignment';
    my %e;
    %e{Few.new('a', 'b')} = 5, 6;
    is-deeply %e, %(a => 5, b => 6), 'to a new hash';
    is-deeply %h{walk('a', 'b')}, (1, 2), 'a class that does Iterable';
    my $w = walk('a', 'b');
    is %h{$w}, 1, 'in a `$` its Str';
}
{
    my %o{Any};
    my $w = walk('a', 'b');
    %o{$w} = 1;
    is %o.elems, 1, 'one key of an object hash in a `$`';
    my \w = walk('a', 'b');
    %o{w} = 1, 2;
    is %o.elems, 3, 'two keys without one';
}
{
    class Named { method Str { 'a' } }
    my &read = -> $k { %h{$k} };
    is read(Named.new), 1, 'the last statement of a block asks an object key for its Str';
    my &exists = -> $k { %h{$k}:exists };
    ok exists(Named.new), 'as :exists does';
}

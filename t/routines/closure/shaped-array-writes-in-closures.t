use Test;

# A write to an element that a shaped array does not have is refused, and one
# in a closure reaches the array, wherever the closure is.

plan 18;

my @one[2];
throws-like { @one[2]++ }, Exception, 'postfix ++ past the end', message => /'Index 2 for dimension 1 out of range (must be 0..1)'/;
throws-like { ++@one[5] }, Exception, 'prefix ++', message => /'Index 5'/;
throws-like { @one[2]-- }, Exception, 'postfix --', message => /'Index 2'/;
is @one.elems, 2, 'the array keeps its length';
@one[1]++; @one[1]++;
is @one[1], 2, 'an element it has is stepped';
@one[*-1]++;
is @one[1], 3, 'also when the index is computed from the length';
my int @native[2];
dies-ok { @native[2]++ }, 'a native array';

sub closures(&code) { code() }

sub in-a-sub {
    my @m[2;2];
    throws-like { @m[1;2] = 5 }, Exception, 'a store past the second dimension', message => /'Index 2 for dimension 2 out of range (must be 0..1)'/;
    throws-like { @m[2;0] = 5 }, Exception, 'past the first', message => /'Index 2 for dimension 1 out of range (must be 0..1)'/;
    throws-like { @m[1;2] := 5 }, Exception, 'a binding';
    closures { @m[0;0] = 1 };
    closures { @m[1;*] = 5, 6 };
    is @m.raku, 'Array.new(:shape(2, 2), [1, Any], [5, 6])', 'stores inside it, one element and a row';
}
in-a-sub;

sub typed {
    my Int @m[2;2];
    throws-like { @m[1;1] = 'x' }, X::TypeCheck::Assignment, 'the element type is checked';
    closures { @m[1;1] = 3 };
    is @m[1;1], 3, 'a value of the type is stored';
}
typed;

sub from-parameters($r, $c) {
    my @m[$r;$c];
    for ^$r X ^$c -> ($i, $j) { @m[$i;$j] = 10 * $i + $j }
    dies-ok { @m[$r - 1;$c] = 5 }, 'a shape from parameters';
    is @m[1;2], 12, 'an element of it';
}
from-parameters(2, 3);

sub growing {
    my @m[*;*;2];
    @m[0;0;0] = 'foo';
    dies-ok { @m[0;0;2] = 9 }, 'the fixed dimension of a shape with stars';
}
growing;

sub nested { my %h; closures { %h{'a';'b'} = 1; %h{'a';'c'} = 2 }; %h }
is nested()<a>.sort.join(','), "b\t1,c\t2", 'an ordinary nested container in a closure';

sub only-written { my @m; closures { @m[0;1] = 3 }; my %h; closures { %h{1;2} = 4 }; @m.raku ~ %h.raku }
is only-written(), '[[Any, 3],]{"1" => ${"2" => 4}}', 'a closure whose only use of the variable is the store';

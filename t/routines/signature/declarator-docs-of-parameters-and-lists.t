use Test;

# The variables of a declared list, the parameters of an anonymous block and
# those of a sub-signature are documented declarations, each a Parameter
# (#25116).

plan 21;

#| list
my ($a1, $a2) = 1, 2;
my ($b1, #= first
    $b2); #= last
#| typed
my Int ($c1, $c2);
#| bound
my ($d1, $d2) := (1, 2);
#| nested list
my (($e1, $e2), $e3);
my $block = -> $f1, #= of a block
    Int $f2 { };
my $anon = sub ($g1, #= of a sub
    $g2) { };
my $unpack = -> $h0, ($h1, #= unpacked
    $h2) { };
sub routine($i0, ($i1, #= inside
    $i2)) { }
sub leading($j0, (
    #| ahead
    $j1, $j2)) { }
sub term(\k0,
    #| behind a term
    Int $k1) { }
class Listed {
    #| attribute
    has ($.l1, $.l2);
}

my %seen = $=pod.map: { .contents.join => .WHEREFORE };

is %seen<list>.raku, 'Mu $a1 is rw', 'a #| ahead of a list documents its first variable';
is %seen<first>.raku, 'Mu $b1 is rw', 'a #= in a list the variable before it';
is %seen<last>.raku, 'Mu $b2 is rw', 'and one behind the list the last one';
is %seen<typed>.raku, 'Int $c1 is rw', 'the type of the list is that of its variables';
is %seen<bound>.raku, 'Mu $d1', 'a bound variable is not writable';
is %seen{'nested list'}.raku, 'Mu $e1 is rw', 'a variable of a nested list';
is %seen<attribute>.raku, 'Mu $.l1 is rw', 'an attribute of a list';
nok Listed.^attributes[0].WHY.?leading, 'which does not document the Attribute';

is %seen{'of a block'}.raku, 'Mu $f1', 'a parameter of a block';
is $block.signature.params[0].WHY, 'of a block', 'and its .WHY';
is %seen{'of a sub'}.raku, '$g1', 'a parameter of an anonymous sub';
is %seen<unpacked>.raku, 'Mu $h1', 'a parameter of a sub-signature';
is $unpack.signature.params[1].sub_signature.params[0].WHY, 'unpacked', 'and its .WHY';

is &routine.WHY, 'inside', 'a #= in the sub-signature of a routine documents the routine';
isa-ok %seen<inside>, Sub, 'which is what the block is about';
is %seen<ahead>.raku, '$j1', 'but a #| there documents the parameter';
is %seen{'behind a term'}.raku, 'Int $k1', 'the parameter behind a sigilless one';

is $=pod.elems, 14, 'nothing else is documented';

{
    #| block
    my $where where { $_ > 0 } = 1;
    isa-ok $=pod.tail.WHEREFORE, Block, 'a variable is declared behind its condition';
    is $=pod.tail.contents, 'block', 'whose block takes the comment';
}

is EVAL("class DL9 \{ has (\$.a, \$.b); #= behind\n }; \$=pod.map(\{ .WHEREFORE.raku ~ ' ' ~ .trailing }).join"),
    EVAL("class DL9b \{ has (\$.a, \$.b #= behind\n ) }; \$=pod.map(\{ .WHEREFORE.raku ~ ' ' ~ .trailing }).join"),
    'a comment behind a list of attributes documents the last one';

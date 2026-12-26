use Test;

# Reductions, hyper operators on itemized lists, `.clone` of an array
# attribute and `.WHICH.join`, each run often enough to be compiled.

plan 34;

sub often(&code) { my $r; $r = code() for ^300; $r }

# [&&] and its relatives
my @t = 1, 2, 3;
my @f = 1, 0, 3;
is-deeply often({ [&&] @t }), 3, '[&&] answers the last value';
is-deeply often({ [&&] @f }), 0, '[&&] answers the first false value';
is-deeply often({ [&&] () }), True, '[&&] of nothing';
is-deeply often({ [||] 0, '', 5, 6 }), 5, '[||]';
is-deeply often({ so [&] True, False }), False, '[&] is a junction';
is-deeply often({ so [&&] @t.map(* > 0) }), True, '[&&] of a map';
is-deeply [\&&](1, 2, 0, 3).List, (1, 2, 0, 0), '[\&&] scans';
{
    my sub infix:<&&>($a, $b) { "$a.$b" }
    is ([&&] 1, 2, 3), '1.2.3', 'a routine of the block stands in for &&';
}
is-deeply ([&&] 1, 2, 3), 3, 'and not after the block';
sub plus($a, $b) { $a + $b }
is-deeply often({ [[&plus]] 1, 2, 3 }), 6, 'a named routine still folds';
{
    sub infix:<minus>($a, $b) is assoc<right> { $a - $b }
    is ([minus] 10, 3, 2), 9, 'a declared associativity is still read';
}

# hyper operators on itemized operands
my %h = min => [1e0, 2e0], len => [3, 4];
my @b = 10, 20;
is-deeply often({ %h<len> <<+>> @b }).List, (13, 24), 'hash element, array';
is-deeply often({ @b <<+>> %h<len> }).List, (13, 24), 'array, hash element';
is-deeply often({ (%h<min> <<+>> (@b <<*>> %h<len>)) }).List, (31e0, 82e0), 'nested';
my $item = (1, 2, 3);
is-deeply often({ ($item >>+<< (2, 4, 6)).raku }), '$(3, 6, 9)', 'an itemized left side itemizes the result';
is-deeply often({ ((2, 4, 6) >>+<< $item).raku }), '(3, 6, 9)', 'an itemized right side does not';
is-deeply often({ (5 <<+>> $item).raku }), '$(6, 7, 8)', 'unless it gives the shape';
is-deeply often({ (@b >>*>> 2).raku }), '[20, 40]', 'array and number';
my @nested = [1, 2], [3, 4];
is-deeply often({ (@nested[1] >>->> 1).List }), (2, 3), 'array element';
is-deeply often({ (@nested.head >>+>> 1).List }), (2, 3), '.head of an array of arrays';
is-deeply often({ (%h<len> <<~>> @b).List }), ('310', '420'), 'an operator that is not arithmetic';
throws-like { %h<len> >>+<< (1, 2, 3) }, X::HyperOp::NonDWIM, 'lengths that do not match';
is-deeply %h<len>, [3, 4], 'the operands are unchanged';

# .clone of an array attribute
class Stack {
    has @.items;
    has Int @.ints;
    method copy() { @!items.clone }
    method copy-ints() { @!ints.clone }
    method put($v) { @!items[0] = $v }
}
my $s = Stack.new(items => (1, [2, 3]), ints => (4, 5));
my $c = often({ $s.copy });
is-deeply $c, [1, [2, 3]], 'the copy';
$c[0] = 9;
is-deeply $s.items, [1, [2, 3]], 'has containers of its own';
$s.put(7);
is-deeply $c, [9, [2, 3]], 'on both sides';
$c[1][0] = 'x';
is $s.items[1][0], 'x', 'and is shallow';
is often({ $s.copy-ints }).of.^name, 'Int', 'a typed array keeps its type';
throws-like { often({ $s.copy-ints })[0] = 'no' }, X::TypeCheck::Assignment, 'and checks it';
{
    class Loud is Array { method clone() { 'mine' } }
    my class Holder { has $.l; method go() { $!l.clone } }
    my $h = Holder.new(l => Loud.new(1, 2));
    is often({ $h.go }), 'mine', "a subclass's own clone";
}

# .WHICH.join
is often({ (1, 2)>>.WHICH.join('|') }), 'Int|1|Int|2', '.WHICH of Ints';
is often({ (1e0, 'a')>>.WHICH.join('|') }), 'Num|1|Str|a', '.WHICH of a Num and a Str';
is often({ (1.WHICH, 'x', 2).join('-') }), 'Int|1-x-2', 'mixed with plain values';
is ().map(*.WHICH).join('|'), '', 'an empty list';

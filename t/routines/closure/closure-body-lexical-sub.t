use Test;

# A `sub` declared in a block's (closure's) body is lexical to each run of the
# block. A closed one is a frame lexical of the block (#17875), also when the
# runtime compiles the block again from its AST (the inline `map` path).

plan 8;

is-deeply <a b c>.map(-> $n { sub wrap($v) { "<$v>" }; wrap($n) }).List,
    ("<a>", "<b>", "<c>"), 'a closed sub in a map block';

is-deeply (1..3).map({ sub sq($x) { $x * $x }; sq($_) }).List, (1, 4, 9),
    'a closed sub in a bare map block';

is-deeply <a b>.map(-> $n { my $t = $n x 2; sub g($v) { "$t:$v" }; g($n) }).List,
    ("aa:a", "bb:b"), 'a sub reading the block\'s variable sees each run\'s value';

my @c;
for 1, 2 -> $v { my $q = $v; sub h { $q }; @c.push(-> { h() }) }
is-deeply @c.map({ $_() }).List, (1, 2), 'a closure keeps its activation\'s sub';

my @subs = (1, 2).map(-> $n { sub id($x) { $x }; &id });
is-deeply @subs.map({ $_(7) }).List, (7, 7), 'an escaped closed sub still runs';

my @sib = (1, 2).map(-> $n { sub base { 2 }; sub outer { base() * 10 }; &outer });
is-deeply @sib.map({ $_() }).List, (20, 20), 'an escaped closed sub calling a closed sibling';


class C {
    my @names = <a b c>;
    method m() { @names.map(-> $name { sub mapify($v) { $v }; $name => mapify($name) }).Map }
}
is-deeply C.new.m, Map.new((a => "a", b => "b", c => "c")), 'a closed sub in a method\'s map block';
is-deeply C.new.m, Map.new((a => "a", b => "b", c => "c")), 'and again (cached recompile)';

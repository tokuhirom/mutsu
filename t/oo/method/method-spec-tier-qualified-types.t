use Test;

# A compiled method body (ADR-22739) keeps running for a package-qualified
# class (`my A::B $x = ...` checks `A::B`), for `%h{$k}:p` in a scope with
# `use`s (the subscript call then carries the lexical-import chain marker),
# and for a body longer than 256 ops.

plan 6;

class My::Pkg::Node {
    has $.key;
    has %.children;

    method setKey($k) { $!key = $k; self }

    method join(My::Pkg::Node $a, My::Pkg::Node $b --> My::Pkg::Node) {
        my My::Pkg::Node $res = My::Pkg::Node.new;
        $res.setKey($a.key);
        for $b.children.keys -> $k {
            $res.children.push: $b.children{$k}:p;
        }
        $res
    }

    method long($n) {
        my $t = 0;
        $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n;
        $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n;
        $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n;
        $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n;
        $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n;
        $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n;
        $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n;
        $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n; $t += $n;
        $t
    }
}

my $leaf = My::Pkg::Node.new(key => 'x');
my $b = My::Pkg::Node.new(key => 'b', children => %(p => $leaf, q => $leaf));
my $a = My::Pkg::Node.new(key => 'a');
my @got;
@got.push: $a.join($a, $b) for ^400;
is @got.elems, 400, 'every call answered';
ok @got.all ~~ My::Pkg::Node, 'each answer is the qualified class';
is @got.map(*.key).unique.join(','), 'a', 'the key is the first argument\'s';
is @got.map({ .children.keys.sort.join }).unique.join(','), 'pq', 'children were pushed as pairs';
ok (@got[0].children<p> === $leaf), 'a pushed pair keeps its value';

my @sums;
@sums.push: $a.long($_) for ^400;
is @sums[399], 399 * 64, 'a body longer than 256 ops';

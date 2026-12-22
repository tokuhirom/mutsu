use Test;

# An interpolated variable takes any chain of postfixes that ends in a
# bracket, so a subscript may follow a method call (#23083).

plan 36;

my $s = "ab";
my $w = "a b";
my @a = <a b>;
my %h = k => 1;

is "$s.comb()[0]|$s.comb()[1]", 'a|b', 'a positional subscript after a call';
is "$w.lines()[0]", 'a b', '... of a list-returning method';
is "@a.reverse()[0]", 'b', '... on an array';
is "@a[].reverse()[0]", 'b', '... after a zen slice';
is "%h.pairs()[0]", "k\t1", '... on a hash';
is "$w.words()[*-1]", 'b', 'a WhateverCode subscript';
is "$w.words()[0,1]", 'a b', 'a slice';
is "$w.words()[0..1].join('-')", 'a-b', 'a call after the slice';
is "$s.comb()[0].uc()", 'A', 'a call after the subscript';
is "$s.comb()[0].uc", 'a.uc', 'a call without parentheses is literal text';
is "$s.comb()[0][0]", 'a', 'two subscripts';
is "$s.comb().[0]", 'a', 'a dotted subscript';
is "$s.comb().[0].uc()", 'A', '... and a call after it';
is "$s.comb()>>.uc()[0]", 'A', 'after a hyper call';
is "$s.uc()[]", 'AB', 'an empty subscript is the whole value';
is qq{$s.comb()[0]}, 'a', 'in qq with other delimiters';
is qq[$s.comb()[0]], 'a', '... square brackets';

class A {
    has %.h = k => 5;
    method m { %!h }
    method code { -> $x { $x + 1 } }
    method own { "$.m()<k> $.h<k>" }
}
my $o = A.new;
is "$o.m()<k> $o.h()<k>", '5 5', 'an angle subscript after a call';
is "$o.m(){'k'} b", '5 b', 'a curly subscript';
is "$o.m()«k» b", '5 b', 'a guillemet subscript';
is "$o.code()(4) b", '5 b', 'a call of what the method returned';
is $o.own, '5 5', 'on a self accessor';

my $f = { a => { b => [1, 2] } };
is "$f<a><b>.reverse()[0]", '2', 'after a subscripted variable';
is "$f.pairs()[0].value()<b>[1]", '2', 'subscripts and calls mixed';

my @i = 1, 0;
is "@a.reverse()[$s.chars() - 1]", 'a', 'an interpolation inside the subscript';

{
    try die "x\ny";
    is "$!.message.lines()[0]", 'x', 'on $!';
    $_ = "ab";
    is "$_.comb()[1]", 'b', 'on $_';
    "xy" ~~ /(.)(.)/;
    is "$0.uc()[0] $/.list()[1]", 'X y', 'on a capture and $/';
}

# What stays literal.
is "$s.comb.[0]", 'a', 'a dotted subscript ends a chain without parentheses';
is "$s.uc[0]", 'ab.uc[0]', 'an undotted one does not';
is "$s.uc()\[0]", 'AB[0]', 'an escaped bracket';
is "$s.uc() [0]", 'AB [0]', 'a bracket after a space';
is "$s.uc().", 'AB.', 'a full stop after a call';
is "$s.uc()..", 'AB..', 'two dots';
is "$s.uc().x", 'AB.x', 'a word after a dot';
is "@a.reverse[0]", '@a.reverse[0]', 'an array with a call without parentheses';

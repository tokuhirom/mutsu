use Test;

# `Point.new(x => $_)` where the topic has no local slot: the named argument
# travels lazily (#19384) and the site reads the topic by name when the
# default constructor answers, or captures its container for any other
# callee. Both must see what the eager capture gave them.

plan 10;

class P { has $.x; has $.y }

my @got;
for ^3 { @got.push: P.new(x => $_, y => $_ * 2) }
is @got.map({ .x ~ ":" ~ .y }).join(","), "0:0,1:2,2:4", 'topic value reaches the default constructor';

my @lists;
for (1, 2), (3, 4) { @lists.push: P.new(x => $_) }
is @lists.map({ .x.elems }).join(","), "2,2", 'a List topic is one attribute value';
is @lists[0].x.raku, "(1, 2)", 'a List topic keeps its shape';

my @a = 10, 20;
my @objs;
for @a { @objs.push: P.new(x => $_) }
@a[0] = 99;
is @objs[0].x, 10, 'the attribute holds a copy of the aliased element';

my $h;
given [1, 2, 3] { $h = P.new(x => $_) }
is $h.x.elems, 3, 'an Array topic from given';

class W {
    method m(*%h) { %h<x> = 7 }
    method r(:$x is raw) { $x = 8 }
}
my $w = W.new;
my $seen;
my $v = 1;
given $v { my $ = $w.m(x => $_); $seen = $_ }
is $seen, 7, 'a named slurpy writes through to the topic';
given $v { my $ = $w.r(x => $_); $seen = $_ }
is $seen, 8, 'a raw named parameter writes through to the topic';

class T {
    has $.x;
    submethod TWEAK(:$x) { }
}
my @t;
for 5, 6 { @t.push: T.new(x => $_) }
is @t.map(*.x).join(","), "5,6", 'a class with TWEAK takes the full path';

my $later;
my $u = 1;
given $u { $later = P.new(x => $_, y => ($_ = 42)) }
todo 'the given topic is captured by value, #19522';
is $later.x, 42, 'a write to the topic in a later argument shows through';
is $later.y, 42, 'the later argument itself';

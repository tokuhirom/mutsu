use v6;
use Test;

# A multi method that a proto's `{*}` picks defers to the built-in method
# behind its class, also when the proto has a body that runs (#25130).
# Every row was run on Rakudo 2026.11.

plan 12;

my @log;
class C {
    has $.x;
    proto method clone(|) { @log.push('proto'); {*} }
    multi method clone(*%h) { callsame }
    proto method gist(|) { @log.push('gist'); {*} }
    multi method gist() { callsame }
    proto method raku(|) { my $text = {*}; "<$text>" }
    multi method raku() { nextsame }
}
is C.new(x => 1).clone.x, 1, 'Mu.clone';
is C.new(x => 1).clone(x => 2).x, 2, 'with its arguments';
is-deeply @log, [<proto proto>], 'the proto ran';
is C.new(x => 1).raku, '<C.new(x => 1)>', 'nextsame to Mu.raku';
is C.new(x => 1).gist, '<C.new(x => 1)>', 'Mu.gist, which calls it';

class N {
    has $.x;
    proto method new(|) { my $made = {*}; $made }
    multi method new(Int $x) { callwith(:$x) }
}
is N.new(3).x, 3, 'Mu.new';

class A is Array {
    proto method push(|) { @log.push('push'); {*} }
    multi method push(\v) { callwith(v + 1) }
}
my $array := A.new;
$array.push(4);
is $array[0], 5, 'the method of a built-in parent';

grammar G {
    proto method parse(|) { my $m = {*}; $m }
    multi method parse($text) { callwith($text.lc) }
    token TOP { <[a..z]>+ }
}
is ~G.parse('ABC'), 'abc', 'Grammar.parse';

# A user method of a parent comes before it.
class B { method clone { "B's" } }
class D is B {
    proto method clone(|) { @log.push('D'); {*} }
    multi method clone() { callsame }
}
is D.new.clone, "B's", 'a user method of a parent';

# A method with nothing behind it does not go on to its caller's.
class Outer { method m { "Outer's" } }
class Inner {
    proto method lone(|) { @log.push('lone'); {*} }
    multi method lone() { callsame }
}
class Sub is Outer {
    method m { my $r = Inner.new.lone; $r.defined ?? $r !! 'nothing' }
}
is Sub.new.m, 'nothing', 'a caller\'s next candidate is not taken';
is Inner.new.lone.raku, 'Nil', 'the answer is Nil';
is Sub.new.m, 'nothing', 'again';

# vim: expandtab shiftwidth=4

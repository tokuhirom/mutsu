use v6;
use Test;

# A coercion type names the type its own scope sees. A caller's lexical class
# spelled like a core type does not change it (#23595).

plan 8;

sub to-str(Str() $x) { $x }
sub to-bool(Bool(Mu) $x) { $x }
sub returned(--> Str()) { 5 }
sub declared($x) { my Str() $y = $x; $y }
class Holder { has Str() $.x }

{
    my class Str { }
    is-deeply to-str(1), '1', 'a parameter';
    is-deeply returned(), '5', 'a return type';
    is-deeply declared(2), '2', 'a variable';
    is-deeply Holder.new(x => 3).x, '3', 'an attribute';
}

{
    my class Bool { }
    is-deeply to-bool(1).raku, 'Bool::True', 'Bool(Mu)';
    ok 1, 'a routine of a module (`ok` takes a Bool(Mu))';
}

{
    my class Other { has $.v; method COERCE($v) { self.new(:$v) } }
    sub to-other(Other() $x) { $x.v }
    is to-other(4), 4, 'a lexical class with a name of its own is still found';
}

is-deeply to-str(6), '6', 'and nothing changed after the blocks';

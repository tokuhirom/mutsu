use Test;

# From the Stache distribution: a method of a type declared inside a routine
# reads the routine's `&`-sigiled parameter or `my &` variable (`&text($raw)`,
# a bare `text($raw)`). The type is composed at parse time, apart from the
# routine, and a nested type's body is compiled in a chunk of its own; neither
# knew the routine's `&` names, so the method looked the name up as a routine
# and died with "Unknown function".
plan 8;

sub param-call(&foo) { class C1 { method m($x) { &foo($x) } }; C1.m(1) }
is param-call(-> $r { "a$r" }), 'a1', 'a method calls the routine\'s & parameter';

sub bare-call(&foo) { class C2 { method m($x) { foo($x) } }; C2.m(2) }
is bare-call(-> $r { "b$r" }), 'b2', 'a bare call of the & parameter';

sub my-var { my &bar = -> $r { "c$r" }; class C3 { method m($x) { bar($x) } }; C3.m(3) }
is my-var(), 'c3', 'a my & variable of the routine';

sub value-read(&foo) { class C4 { method m { &foo.raku.contains('->') } }; C4.m }
ok value-read(-> $r { $r }), 'reading the & parameter as a value';

sub named(:&text) { class C5 { method m($x) { &text($x) } }; C5.m(5) }
is named(text => -> $r { "e$r" }), 'e5', 'a named & parameter';

sub nested(:&text) {
    -> $raw {
        class G6 { class A6 { method m($x) { &text($x) } } };
        G6::A6.m($raw)
    }
}
is nested(text => -> $r { "f$r" })('x'), 'fx', 'a type nested in a type in a block of the routine';

sub in-grammar(:&text) {
    -> $raw {
        grammar G7 {
            token TOP { .+ }
            class Actions { method TOP($/) { make &text(~$/) } }
        }
        G7.parse($raw, actions => G7::Actions).made
    }
}
is in-grammar(text => -> $r { "g$r" })('y'), 'gy', 'an action class nested in a grammar';

sub later-call(&foo) { class C8 { method m($x) { foo($x) } }; C8 }
is later-call(-> $r { "h$r" }).m(8), 'h8', 'the method still sees it after the routine returned';

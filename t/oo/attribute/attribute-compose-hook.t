use Test;
use MONKEY-SEE-NO-EVAL;

# `Attribute.compose`: hooks that a role overrides.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 5;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q:to/CODE/, "775\n";
    my role H { method compose(Mu \p) { p.^add_method(self.name.substr(2), method { 77 }) unless p.^declares_method(self.name.substr(2)); } }; multi trait_mod:<is>(Attribute $a, :$h!) { $a does H }; my class C { has $.a is h is rw; has $.b is h; method b { 5 } }; say C.new(:a(1), :b(2)).a, C.new(:a(1), :b(2)).b
    CODE

shows Q:to/CODE/, "775\n";
    my role H { method compose(Mu \p) { p.^add_method(self.name.substr(2), method { 77 }) unless p.^lookup(self.name.substr(2)); } }; multi trait_mod:<is>(Attribute $a, :$h!) { $a does H }; my class C { has $.a is h is rw; has $.b is h; method b { 5 } }; say C.new(:a(1), :b(2)).a, C.new(:a(1), :b(2)).b
    CODE

shows Q:to/CODE/, "775\n";
    my role H { method compose(Mu \p) { p.^add_method(self.name.substr(2), method { 77 }) unless p.^can(self.name.substr(2)); } }; multi trait_mod:<is>(Attribute $a, :$h!) { $a does H }; my class C { has $.a is h is rw; has $.b is h; method b { 5 } }; say C.new(:a(1), :b(2)).a, C.new(:a(1), :b(2)).b
    CODE

shows Q:to/CODE/, "Nil\n";
    my class C { has $.a }; say C.^attributes[0].compose(C).raku
    CODE

shows Q:to/CODE/, "Nil\n1\n";
    my class C { has $.a }; say C.^attributes[0].compose(C, :compiler_services(1)).raku; say Attribute.^can('compose').elems
    CODE

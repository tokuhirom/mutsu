use Test;

# The `is` traits of a `regex`, `token` or `rule` declaration go to
# `trait_mod:<is>`, and one nothing takes is refused (#23411).

plan 14;

my @seen;
multi trait_mod:<is>(Regex $r, :$zork!) { @seen.push: $r.name => $zork }

BEGIN my $three = 3;
my regex plain is zork { a }
is @seen.tail.raku, (plain => True).raku, 'a lexical regex';
my token arg is zork(4) { a }
is @seen.tail.raku, (arg => 4).raku, '... with an argument';
my rule var is zork($three) { a }
is @seen.tail.raku, (var => 3).raku, '... that is a variable';
ok "a" ~~ &plain, 'the regex still matches';

@seen = ();
{
    my grammar G {
        token TOP is zork { <inner> }
        my rule inner is zork("x") { a }
    }
    is G.parse("a").Str, 'a', 'a grammar with traited rules parses';
}

sub twice { my token t is zork { a }; "a" ~~ &t }
twice; my $once = @seen.elems; twice;
is @seen.elems, $once, 'entering a routine again does not apply the trait again';

sub output($code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    ($out, $proc.err.slurp(:close));
}

my $handler = 'multi trait_mod:<is>(Regex $r, :$zork!) { say $r.^name, " ", $r.name }; ';
is output($handler ~ 'grammar G { token t is zork { a }; rule u is zork { a } }')[0],
    "Regex t\nRegex u\n", 'the rules of a grammar, in order';
is output($handler ~ 'role R { token r is zork { a } }; grammar G does R { }; grammar H does R { }')[0],
    "Regex r\n", 'a rule of a role, once';
is output($handler.subst('Regex $r', 'Method $r') ~ 'grammar G { token t is zork { a } }')[0],
    "Regex t\n", 'a handler that takes a Method takes a rule';

my $unknown = "Can't use unknown trait 'is' -> 'zork' in regex declaration";
for 'my regex r is zork { a }; say 1',
    'grammar G { token t is zork { a } }; say 1',
    'grammar G { rule t is zork("x") { a } }; say 1',
    'multi trait_mod:<is>(Sub $r, :$zork!) { }; my token r is zork { a }; say 1' -> $code {
    my ($out, $err) = output($code);
    ok $out eq '' && $err.contains($unknown), "refused: $code";
}

is output('grammar G { token t is export is rw is pure { a } }; my rule r is DEPRECATED("x") { a }; say 1')[0],
    "1\n", 'the core routine traits are taken';

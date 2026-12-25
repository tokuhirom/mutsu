use Test;

# The `is` traits of a `regex`, `token` or `rule` declaration go to
# `trait_mod:<is>`, and one nothing takes is refused (#23411).

plan 18;

# The handler runs while the program compiles, so everything is seen up front.
my %seen;
multi trait_mod:<is>(Regex $r, :$zork!) { %seen{$r.name}.push: $zork }

BEGIN my $three = 3;
my regex plain is zork { a }
my token arg is zork(4) { a }
my rule var is zork($three) { a }
is-deeply %seen<plain>.List, (True,), 'a lexical regex';
is-deeply %seen<arg>.List, (4,), '... with an argument';
is-deeply %seen<var>.List, (3,), '... that is a variable';
ok "a" ~~ &plain, 'the regex still matches';

{
    my grammar G {
        token TOP is zork { <inner> }
        rule inner is zork("x") { a }
    }
    is G.parse("a").Str, 'a', 'a grammar with traited rules parses';
}

sub twice { my token t is zork { a }; "a" ~~ &t }
twice; twice;
is-deeply %seen<t>.List, (True,), 'entering a routine again does not apply the trait again';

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

# The traits run where the declaration stands among the BEGINs, in a nested
# block too, and once.
my $order = $handler ~ 'BEGIN say "b1"; ';
is output($order ~ 'my token r is zork { a }; BEGIN say "b2"; say "run"')[0],
    "b1\nRegex r\nb2\nrun\n", 'between two BEGINs of the unit';
is output($handler ~ '{ BEGIN say "b1"; my token r is zork { a }; BEGIN say "b2"; say "run" }')[0],
    "b1\nRegex r\nb2\nrun\n", 'between two BEGINs of a block';
is output($handler ~ 'BEGIN { my token r is zork { a }; say "b" }; say "run"')[0],
    "Regex r\nb\nrun\n", 'in a BEGIN';
is output('role H { method hi { "hi" } }; multi trait_mod:<is>(Regex $r, :$zork!) { $r does H }; '
        ~ '{ my token r is zork { a }; BEGIN say &r.hi; say &r.hi }')[0],
    "hi\nhi\n", 'a role the trait mixes in is there in the BEGIN and after it';

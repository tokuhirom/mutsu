use Test;

# A mistake inside a nested expression is reported as what it is, not as a
# failure of the construct around it.

my @sources =
    'sub f($x = "\d") { }',
    'sub f(:$x = "\d") { }',
    'my &f = -> $x = "\d" { }',
    'for 1 -> $x = "\d" { }',
    'class A { multi method m($x = "\d") { } }',
    'sub f([$x = "\d"]) { }',
    'role R[$x = "\d"] { }',
    'role R[$x where "\d"] { }',
    'sub f(--> "\d") { }',
    '[+] 1, "\d"',
    '[\+] 1, "\d"',
    '[1, "\d"]',
    '[1; "\d"]',
    'my @a; @a[0] ~= "\d"',
    'my %h; %h<a> //= "\d"',
    'my @a; say @a[0] ~= "\d"',
    '"$("\d")"',
    '"@("\d")[]"',
    '"%(a => "\d")<a>"',
    '"$[1, "\d"]"',
    '«a "\d"»',
    '/$("\d")/',
    '/@("\d")/',
    '/<$("\d")>/',
    '/<foo("\d")>/',
    '/<foo: "\d">/',
    '/<x=foo("\d")>/',
    '/:my $x = "\d"; a/',
    's:nth("\d")/a/b/',
    'm:x("\d")/a/',
    'S:nth(1, "\d")/a/b/',
    ;

plan @sources + 4;

for @sources -> $source {
    throws-like { $source.EVAL }, X::Backslash::UnrecognizedSequence,
        $source, sequence => 'd';
}

# The same constructs without a mistake.
{
    sub f($x = "d", :$y = "e") { $x ~ $y }
    is f, 'de', 'defaults of parameters';
    role R[$x = "d"] { method m { $x } }
    is (class :: does R { }).m, 'd', 'default of a type parameter';
    my @a;
    @a[0] ~= "d";
    is "@a[] $("d") $[1, "d"]", 'd d 1 d', 'contextualizers in a string';
    my regex foo($x) { $x }
    ok 'abd' ~~ /:my $x = "b"; $x $("d") | <foo("d")>/, 'code in a regex';
}

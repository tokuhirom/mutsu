use Test;

# `&atomic-*`, `&cas`, `&full-barrier` and `&EVALFILE` have rakudo's shape: a
# proto with its candidates, whose bodies are the `nqp::` atomic ops (#20221).
# Signatures checked against rakudo 2026.11.

my %shape =
    atomic-fetch     => (':($, *%)', ':($source is rw)', ':(atomicint $source is rw)'),
    atomic-assign    => (':($, $, *%)', ':($target is rw, \value)', ':(atomicint $target is rw, int $value)',
                         ':(atomicint $target is rw, Int:D $value)', ':(atomicint $target is rw, $value)'),
    atomic-fetch-inc => (':($, *%)', ':(atomicint $target is rw --> atomicint)'),
    atomic-fetch-dec => (':($, *%)', ':(atomicint $target is rw --> atomicint)'),
    atomic-inc-fetch => (':($, *%)', ':(atomicint $target is rw --> atomicint)'),
    atomic-dec-fetch => (':($, *%)', ':(atomicint $target is rw --> atomicint)'),
    atomic-fetch-add => (':($, $, *%)', ':(atomicint $target is rw, int $add --> atomicint)',
                         ':(atomicint $target is rw, Int:D $add --> atomicint)', ':(atomicint $target is rw, $add --> atomicint)'),
    cas              => (':(Mu $, Mu $, Mu $?, *%)', ':(Mu $target is rw, Mu \expected, Mu \value)',
                         ':(Mu $target is rw, &code)', ':(atomicint $target is rw, int $expected, int $value)',
                         ':(atomicint $target is rw, Int:D $expected, Int:D $value)',
                         ':(atomicint $target is rw, $expected, $value)', ':(atomicint $target is rw, &code)'),
    full-barrier     => (':(*%)', ':( --> Nil)'),
    EVALFILE         => (':($, *%)', ':($filename, :$lang = "Raku", :$check)');

plan %shape.elems * 2 + 12;

for %shape.sort -> $pair {
    my $name = $pair.key;
    my @want = |$pair.value;
    my &r = ::("&$name");
    is &r.signature.raku, @want[0], "&$name is rakudo's proto";
    is-deeply &r.candidates.map(*.signature.raku).List, @want[1..*].List,
        "&$name has rakudo's candidates";
}

my atomicint $a = 5;
is &atomic-fetch-sub($a, 2), 5, '&atomic-fetch-sub returns the old value';
is $a, 3, '... and subtracts';
is &atomic-sub-fetch($a, 1), 2, '&atomic-sub-fetch returns the new value';
is &atomic-inc-fetch($a), 3, '&atomic-inc-fetch';
is &atomic-fetch-dec($a), 3, '&atomic-fetch-dec returns the old value';
is &cas($a, 2, 7), 2, '&cas on an atomicint';
is $a, 7, '... swaps';
is &cas($a, * + 1), 8, '&cas with a code block on an atomicint';

my $plain = 1;
throws-like { &atomic-fetch-inc($plain) }, X::Multi::NoMatch,
    'an atomicint candidate refuses a plain Int variable';
throws-like { &cas($plain, 1, 2, 3) }, Exception,
    message => 'Too many positionals passed; expected 2 or 3 arguments but got 4',
    "the proto's arity refuses too many arguments";
is &full-barrier(), Nil, '&full-barrier returns Nil';

my $x = 5;
is &EVALFILE($*PROGRAM.parent(3).add('fixtures/evalfile-caller-x.raku')), 6,
    "&EVALFILE evaluates in its caller's scope";

use Test;

# `take`, `take-rw`, `succeed` and `done` are code objects with rakudo's
# multi signatures (ADR-20164, #20164). Called through `&name`, each acts on
# its caller's gather, topicalizer or supply, as the direct call does.

plan 17;

for <take take-rw succeed done> -> $name {
    my &r = ::("&$name");
    is &r.signature.raku, ':(|)', "&$name is a proto with rakudo's signature";
}
is &take.candidates.map(*.signature.raku).join(' '),
    ':() :(\value) :(|)', '&take has rakudo\'s candidates';
is &succeed.candidates.map(*.signature.raku).join(' '),
    ':( --> Nil) :(\x --> Nil) :(| --> Nil)', '&succeed has rakudo\'s candidates';
is &done.candidates.map(*.signature.raku).join(' '),
    ':( --> Nil) :(Mu \value --> Nil)', '&done has rakudo\'s candidates';

my &t = &take;
is-deeply gather { t(1); t(2, 3); (4, 5).map(&take) }.List, (1, (2, 3), 4, 5),
    '&take takes one value, or the argument List';
throws-like { gather { t() }.eager }, Exception,
    message => "take without parameters doesn't make sense",
    '&take with no arguments dies';

my &trw = &take-rw;
my @a = 1, 2;
my $g := gather { trw(@a[0]) };
for $g -> $x is rw { $x = 10 }
is @a[0], 10, '&take-rw takes the container';
sub take-param(\v) { take-rw v }
my $h := gather { take-param(@a[1]) };
$h[0] = 20;
is @a[1], 20, 'take-rw of a sigilless parameter takes its container';

my &s = &succeed;
is (given 1 { when 1 { s(5); 9 } }), 5, '&succeed leaves the when with its value';
is-deeply (given 1 { when 1 { s(5, 6) } }), (5, 6), '&succeed with two values leaves a List';
is-deeply (given 1 { when 1 { succeed(5, 6) } }), (5, 6), 'so does the direct call';

my &d = &done;
my @got;
my $done = 0;
supply { emit 1; d(2); emit 3 }.tap({ @got.push($_) }, done => { $done++ });
is-deeply @got, [1, 2], '&done with a value emits it before completing';
supply { emit 1; d() }.tap({ @got.push($_) }, done => { $done++ });
is $done, 2, '&done completes the supply';
is-deeply gather { take 7 }.List, (7,), 'the direct take still works';

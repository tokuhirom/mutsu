use v6;
use Test;

plan 4;

# `Mu.ACCEPTS` is `===`, which is `WHICH`-based: a class overriding `WHICH`
# matches another instance with the same identity (NepaliDateTime, #22966).
class P { has $.n }
class V { has $.n; method WHICH { ValueObjAt.new("V|$!n") } }

my $p = P.new(n => 1);
ok $p ~~ $p, 'an object matches itself';
nok P.new(n => 1) ~~ P.new(n => 1), 'without a WHICH override, distinct objects do not match';
ok V.new(n => 1) ~~ V.new(n => 1), 'the same WHICH matches';
nok V.new(n => 1) ~~ V.new(n => 2), 'a different WHICH does not';

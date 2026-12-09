use Test;

# ADR-11276 §9.224: a `Version` subclass's `parts`, `plus` and `whatever` run
# on the `Version` it carries through the general native-base redirect; the
# instance dispatcher no longer names the three. Expectations are rakudo
# 2026.11's.

plan 7;

class V is Version { }

my $v = V.new('1.2.3+');
is-deeply $v.parts, (1, 2, 3), 'parts of the carried version';
ok $v.plus, 'plus';
nok $v.whatever, 'whatever';

my $w = V.new('1.*.3');
ok $w.whatever, 'whatever with a star part';

{
    my $m = 'plus';
    ok $v."$m"(), 'plus through a dynamic name';
}

class Own is Version { method parts { 'own' } }
is Own.new('1.2').parts, 'own', "a subclass's own parts wins";

isa-ok $v, Version, 'the instance is a Version';

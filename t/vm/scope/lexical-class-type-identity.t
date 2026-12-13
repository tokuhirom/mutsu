use Test;

# A block's `my class K` is a type of its own, not the unit's `class K`,
# although both are spelled `K` (#21834). Expected values checked on
# rakudo 2026.11.

plan 12;

class K { method who { "unit" } }

my $o = do { my class K { method who { "block" } }; K.new };
nok $o ~~ K, 'a block class instance does not smartmatch the unit class';
nok $o ~~ K:D, '... nor the unit class with a :D smiley';
ok K.new ~~ K, 'the unit class instance still matches the unit class';

sub takes-unit(K $x) { $x.who }
nok (try takes-unit($o)).defined, 'a unit-level K parameter rejects the block class instance';
is takes-unit(K.new), 'unit', 'and accepts the unit class instance';

throws-like { my K $v = $o }, X::TypeCheck::Assignment,
    'a unit-level K variable rejects the block class instance';

{
    my class K { method who { "block" } }
    sub inner(K $x) { $x.who }
    is inner(K.new), 'block', 'inside the block, K names the block class';
    my K $v = K.new;
    is $v.who, 'block', 'a K variable inside the block holds the block class';
    ok K.new ~~ K, 'the block class instance matches K inside the block';
    my class Holder { has K $.k }
    is Holder.new(k => K.new).k.who, 'block', 'an attribute typed K inside the block';
    multi m(K $x) { "block-k" }
    multi m($x) { "other" }
    is m(K.new), 'block-k', 'a multi candidate typed K inside the block';
}

my $p = do { my class K { }; K.new ~~ K };
ok $p, 'a block class instance matches its own class inside the block';

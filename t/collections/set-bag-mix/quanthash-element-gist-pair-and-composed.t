use Test;

# A quant hash renders an object element through the element's own `gist`,
# also when the object sits in a Pair element and when a role is mixed into
# the quant hash with `but` (#20695).

plan 7;

class E { method gist { 'e-gist' }; method Str { 'e-str' } }

is mix(E.new => 0.5).gist, 'Mix(e-gist => 0.5)', 'an object key of a Pair element';
is set((1 => E.new)).gist, 'Set(1 => e-gist)', 'an object value of a Pair element';
is (set(E.new) but role R {}).gist, 'Set+{R}(e-gist)', 'a Set with a role mixed in';
is (bag(E.new) but role Q {}).gist, 'Bag+{Q}(e-gist)', 'a Bag with a role mixed in';
is (mix(E.new => 0.5) but role T {}).gist, 'Mix+{T}(e-gist => 0.5)',
    'a Mix with a role mixed in and a Pair element';
is (set(1, 2) but role S {}).gist, 'Set+{S}(1 2)', 'plain elements keep the composed name';
is (set(E.new) but role U {}).Str, 'e-str', 'Str of a mixed-in Set still uses the element Str';

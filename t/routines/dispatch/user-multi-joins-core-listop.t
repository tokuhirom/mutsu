use Test;

# A `multi` of a core routine's name adds a candidate to the core routine,
# whichever routine it is (#23070): a call the new candidate does not take
# still reaches the core ones.

plan 38;

class Zz {}

multi pick(Zz:D $a) { 'mine' }
multi roll(Zz:D $a) { 'mine' }
multi set(Zz:D $a) { 'mine' }
multi bag(Zz:D $a) { 'mine' }
multi mix(Zz:D $a) { 'mine' }
multi list(Zz:D $a) { 'mine' }
multi slip(Zz:D $a) { 'mine' }
multi hash(Zz:D $a) { 'mine' }
multi chrs(Zz:D $a) { 'mine' }
multi split(Zz:D $a, Zz:D $b) { 'mine' }
multi index(Zz:D $a, Zz:D $b) { 'mine' }
multi rindex(Zz:D $a, Zz:D $b) { 'mine' }
multi samecase(Zz:D $a, Zz:D $b) { 'mine' }
multi reduce(Zz:D $a) { 'mine' }
multi produce(Zz:D $a) { 'mine' }
multi map(Zz:D $a) { 'mine' }
multi grep(Zz:D $a) { 'mine' }
multi sort(Zz:D $a) { 'mine' }

is pick(Zz.new), 'mine', 'pick: the new candidate';
is-deeply pick(1, 5).List, (5,), '... and the core one';
is roll(Zz.new), 'mine', 'roll: the new candidate';
is-deeply roll(1, 5).List, (5,), '... and the core one';
is set(Zz.new), 'mine', 'set: the new candidate';
is-deeply set(1, 2), (1, 2).Set, '... and the core one';
is bag(Zz.new), 'mine', 'bag: the new candidate';
is-deeply bag(1, 1), (1, 1).Bag, '... and the core one';
is mix(Zz.new), 'mine', 'mix: the new candidate';
is-deeply mix(1, 2), (1, 2).Mix, '... and the core one';
is list(Zz.new), 'mine', 'list: the new candidate';
is-deeply list(1, 2), (1, 2), '... and the core one';
is slip(Zz.new), 'mine', 'slip: the new candidate';
is-deeply slip(1, 2), (1, 2).Slip, '... and the core one';
is hash(Zz.new), 'mine', 'hash: the new candidate';
is-deeply hash('a', 1), { a => 1 }, '... and the core one';
is chrs(Zz.new), 'mine', 'chrs: the new candidate';
is chrs(65, 66), 'AB', '... and the core one';
is split(Zz.new, Zz.new), 'mine', 'split: the new candidate';
is-deeply split(',', 'a,b').List, ('a', 'b'), '... and the core one';
is index(Zz.new, Zz.new), 'mine', 'index: the new candidate';
is index('abc', 'b'), 1, '... and the core one';
is rindex(Zz.new, Zz.new), 'mine', 'rindex: the new candidate';
is rindex('abab', 'a'), 2, '... and the core one';
is samecase(Zz.new, Zz.new), 'mine', 'samecase: the new candidate';
is samecase('a', 'B'), 'A', '... and the core one';

# An operator or a routine passed to the core candidate.
is reduce(&infix:<+>, 1, 2), 3, 'reduce with an operator';
is reduce(&max, 1, 2), 2, 'reduce with a core routine';
my $op = &infix:<+>;
is reduce($op, 1, 2), 3, 'reduce with an operator in a variable';
is-deeply produce(&infix:<+>, 1, 2).List, (1, 3), 'produce with an operator';
is-deeply map(&uc, <a b>).List, <A B>, 'map with a core routine';
is-deeply grep(&prefix:<?>, (0, 2)).List, (2,), 'grep with an operator';
is-deeply sort(&infix:<leg>, (2, 1)).List, (1, 2), 'sort with an operator';

# A one-argument slurpy renders with its `+`.
is &pick.candidates.map(*.signature.gist).join(' '), '($n, +values) (Zz:D $a)',
    '.candidates lists both';
sub one-sigilless(+values) { }
sub one-array(+@values) { }
is &one-sigilless.signature.raku, ':(+values)', '.signature.raku of +values';
is &one-array.signature.raku, ':(+@values)', '... of +@values';
nok &one-sigilless.signature.params[0].capture, '+values is no capture';
ok &one-sigilless.signature.params[0].slurpy, '... but slurpy';

use Test;

# A `.flat` of a list that holds a cross of a `.map` or `.flat` flattens it
# (#25226, Lingua::EN::Numbers::Cardinal).

plan 6;

is-deeply (0, (<a b>.map({ $_ }).flat X~ "i")).flat.List, (0, 'ai', 'bi'), 'a cross of a mapped list';
is-deeply (0, ((<a b>, <c d>).flat X~ "i")).flat.List, (0, 'ai', 'bi', 'ci', 'di'), 'of a flat list';
is-deeply (0, (<a b>.map({ $_ }).flat Z~ <i j>)).flat.List, (0, 'ai', 'bj'), 'a zip';
is (0, (<a b>.map({ $_ }).flat X~ "i")).flat.elems, 3, 'counted';
is-deeply (0, ((gather { take 1; take 2 }).flat X~ "i")).flat.List, (0, '1i', '2i'), 'of a gather';
my @a = (0, (<a b>.map({ $_ }).flat X~ "i")).flat;
is-deeply @a, [0, 'ai', 'bi'], 'stored in an array';

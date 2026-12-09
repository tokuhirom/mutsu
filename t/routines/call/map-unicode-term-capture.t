use Test;

# A `.map`/`.grep` callback's inline plan leaves out the captured names its
# body cannot reach. Sigilless terms with Unicode names (`\ℕ`, Math::Sequences'
# `ℕ`/`𝕀`) and their constant/bound metadata count as such names once the body
# does not mention them (#19680); a body that does mention one still sees its
# own capture, not the consuming frame's binding.

plan 6;

constant ℕ = 5;
my \𝕀 = 7;

my &adds-n = { $_ + ℕ };
my &adds-i = { $_ + 𝕀 };
my &plain = { $_ * 2 };

sub consume(&c) {
    my \ℕ = 100;
    my \𝕀 = 200;
    (1, 2).map(&c).List;
}

is-deeply consume(&adds-n), (6, 7), 'a body naming a Unicode constant reads its own capture';
is-deeply consume(&adds-i), (8, 9), 'a body naming a Unicode sigilless term reads its own capture';
is-deeply consume(&plain), (2, 4), 'a body naming neither runs unaffected';

sub after-map() {
    my \ℕ = 100;
    (1, 2).map(&plain).List;
    ℕ;
}
is after-map(), 100, 'the consuming frame keeps its own Unicode term after the map';

is-deeply (1, 2, 3).grep({ $_ > ℕ - 4 }).List, (2, 3), 'grep with a Unicode constant';
is-deeply (^3).map({ ℕ + 𝕀 + $_ }).List, (12, 13, 14), 'both terms in one body';

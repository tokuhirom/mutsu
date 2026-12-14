use Test;

# An enum whose body names a constant bound to a static word list is known
# to the parse of its own unit (#22121).

plan 8;

sub kind($v) { $v.WHAT }

constant @l = <GhA GhB>;
enum GhColor (@l);
is kind(GhB).^name, 'GhColor', 'enum (@l) over constant @l = <...>';
is GhB.value, 1, 'its values count from 0';

constant L = <TwX TwY>;
enum Tw (L);
is kind(TwY).^name, 'Tw', 'enum (L) over a sigilless constant';
is TwX.key, 'TwX', 'the key is the word';

constant C = <Ca Cb> X~ <x y>;
enum EC (C);
is kind(Cby).^name, 'EC', 'enum over a constant cross product';
is Cay.value, 1, 'cross product values in order';

{
    constant @inner = <InA InB>;
    enum Inner (@inner);
    is kind(InB).^name, 'Inner', 'a constant in a block';
}

# A bare call form, which needs the parser to know the term.
is (kind GhA).^name, 'GhColor', 'listop call over the enum value';

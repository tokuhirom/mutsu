use Test;

# ADR-11276 §9.243: `.squish` on an `@` variable is `Any.squish`'s row, and
# `@a .= squish` writes its result back through the ordinary `.=` path.

plan 14;

my @a = 1, 1, 2, 2, 3;
is-deeply @a.squish.List, (1, 2, 3), 'squish on an @ variable';
is-deeply @a.squish.WHAT, Seq, 'it answers a Seq';
is-deeply @a, [1, 1, 2, 2, 3], 'the variable is left alone';
@a .= squish;
is-deeply @a, [1, 2, 3], '.= squish writes the result back';

my @b = 1, 1, 2;
my $s = @b;
is-deeply @b.squish.List, (1, 2), 'squish of an array shared with a scalar';

my @d = 1, 1, 2;
my @e := @d;
is-deeply @e.squish.List, (1, 2), 'squish through a := binding';

sub g(\x) { x.squish.List }
is-deeply g(@d), (1, 2), 'squish through a raw parameter';

my @h = <a A b>;
is-deeply @h.squish(:as(*.lc)).List, <a b>, 'squish with :as';

my @i = 1, 1, 2;
@i .= squish(:with(&[==]));
is-deeply @i, [1, 2], '.= squish with :with';

my Int @t = 1, 1, 2;
@t .= squish;
is-deeply @t.List, (1, 2), '.= squish on a typed array';
is @t.of.^name, 'Int', '... which stays typed';
is @t.WHAT.^name, 'Array[Int]', '... as an Array[Int]';

class C { has @.x = 1, 1, 3; method m { @!x .= squish; @!x } }
is-deeply C.new.m, [1, 3], '.= squish on an attribute';

my $m = 'squish';
is-deeply @a."$m"().List, (1, 2, 3), 'a dynamic squish name reaches the same row';

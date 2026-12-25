use Test;

# `.squish(:as, :with)` of a Supply over given values reads the squished
# values, though the Seq it takes them from runs the callbacks when read.

plan 4;

sub seen(Supply $s) { my @got; $s.tap({ @got.push($_) }); @got.join(' ') }

is seen(Supply.from-list(1 .. 10).squish(:as(* div 2))), '1 2 4 6 8 10', ':as';
is seen(Supply.from-list(<a A B b c C A>).squish(:with({ $^a.lc eq $^b.lc }))),
    'a B c A', ':with';
is seen(Supply.from-list(<a AA B bb cc C AA>).squish(
        :as(*.substr(0, 1)), :with({ $^a.lc eq $^b.lc }))),
    'a B cc AA', ':as and :with';
is seen(Supply.from-list(1, 1, 2, 2, 1).squish), '1 2 1', 'no callback';

use Test;

# A `my @x` declaration creates a fresh Array even when an earlier
# same-named variable in another block was bound to a List carrying element
# cells (`@x := @x.sort.List`). The declaration used to write through those
# cells instead (ParaSeq t/15-ParaIterator, #21568). Expected answers are
# rakudo 2026.11's.

plan 6;

for 1 { my @p = 3, 1, 2; @p := @p.sort.List; }
my @p;
is @p.^name, 'Array', 'a later `my @p` is an Array';
is @p.elems, 0, 'a later `my @p` is empty';

for 1 { my @q = 3, 1, 2; @q := @q.reverse.List; }
for 1 { my @q = 7, 8; is-deeply @q, [7, 8], 'a later `my @q = ...` in another loop gets its own values'; }

sub take-it(\target) { target.push(9) for ^2; target }
for 1 { my @r = 1, 2; @r := @r.sort.List; }
for 1 { is-deeply take-it(my @r), [9, 9], 'a `my @r` argument is a fresh Array'; }

for ^2 -> $i {
    my @s;
    is @s.^name, 'Array', "iteration $i starts with a fresh Array";
    my @t = 5, 4;
    @s := @t.sort.List;
}

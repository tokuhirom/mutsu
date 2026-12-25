use Test;

# A HyperSeq or RaceSeq gives its elements to whatever iterates it (#24183).

plan 46;

sub h() { (1, 2, 3).hyper.map(* * 2) }
sub r() { (1, 2, 3).race(:degree(1)).map(* * 2) }

is-deeply (|h(), 9), (2, 4, 6, 9), 'slipped into a list';
is-deeply [|r(), 9], [2, 4, 6, 9], 'slipped into an array';
is-deeply (h() »+» 1).List, (3, 5, 7), '»+» with a scalar';
is-deeply (h() »+« (1, 2, 3)).List, (3, 6, 9), '»+« on the left';
is-deeply ((1, 2, 3) »+« h()).List, (3, 6, 9), '»+« on the right';
is-deeply (-« h()).List, (-2, -4, -6), 'prefix -«';

ok 4 ∈ h(), '∈';
nok 5 ∈ h(), '∈ of a missing value';
ok h() ∋ 6, '∋';
is-deeply h() ∪ (1,), set(1, 2, 4, 6), '∪';
is-deeply (h() (&) (2, 3)), set(2), '(&)';
ok (2, 4) (<=) h(), '(<=)';
is-deeply set(h()), set(2, 4, 6), 'set()';
is bag((1, 1).hyper).total, 2, 'bag()';

ok ?(4 == any(h())), 'any() finds one';
ok ?(1 < all(h())), 'all()';
nok ?(4 == none(h())), 'none()';
ok ?(4 == one(h())), 'one()';

is-deeply h()[0, 2], (2, 6), 'a slice';
is h()[1], 4, 'one element';
is-deeply h()[^2], (2, 4), 'a range slice';

is sum(h()), 12, 'sum';
is max(h()), 6, 'max';
is min(h()), 2, 'min';
is elems(h()), 3, 'elems';
is-deeply sort(-*, h()).List, (6, 4, 2), 'sort';
is-deeply reverse(h()).List, (6, 4, 2), 'reverse';
is-deeply map(* + 1, h()).List, (3, 5, 7), 'map';
is slip(h()).elems, 3, 'slip';
ok h() == 3, '== compares the count';

sub slurpy(*@x) { @x.elems }
sub plus(+@x) { @x.elems }
sub raw(**@x) { @x.elems }
is slurpy(h()), 3, '*@x';
is slurpy(0, h()), 4, '*@x after another argument';
is slurpy(|h()), 3, '|h() to *@x';
is plus(h()), 3, '+@x';
is raw(h()), 1, '**@x keeps it whole';

{
    my @a = 1;
    @a.append: h();
    is-deeply @a, [1, 2, 4, 6], '.append';
    @a = 1;
    @a.prepend: h();
    is-deeply @a, [2, 4, 6, 1], '.prepend';
    @a = ();
    append @a, h();
    is-deeply @a, [2, 4, 6], 'append';
    @a.push: h();
    is @a.elems, 4, '.push adds it as one element';
}

isa-ok h().item, HyperSeq, '.item';

is-deeply (1 .. 9).hyper(:batch(4)).map({ next if $_ %% 2; $_ }).List, (1, 3, 5, 7, 9), 'next in map';
is-deeply (1 .. 9).hyper(:batch(4)).map({ last if $_ == 6; $_ }).List, (1, 2, 3, 4, 5), 'last in map ends it';
is-deeply (1 .. 9).hyper(:batch(1)).map({ last if $_ == 3; $_ }).List, (1, 2), 'last drops the later batches';
is-deeply (1 .. 9).race(:batch(1)).grep({ next if $_ == 2; $_ < 5 }).sort.List, (1, 3, 4), 'next in grep';
is-deeply (1 .. 9).hyper(:batch(4)).grep({ last if $_ == 6; True }).List, (1, 2, 3, 4, 5), 'last in grep';
throws-like { (1, 2).hyper.map({ die 'no' }).elems }, Exception, 'a mapper that dies still dies';

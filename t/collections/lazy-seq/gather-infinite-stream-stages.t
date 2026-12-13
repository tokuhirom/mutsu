use Test;

# A streaming stage (`.flat`, `.skip`, `.pairs`, `.rotor`) over a gather, or
# over a `.map` of one, pulls the gather on demand, so an infinite gather
# answers instead of hanging (#22017).

plan 12;

is-deeply (gather { take $_ for 1..* }).map({ ($_, $_).map({ $_ }) }).flat.head(4).List,
    (1, 1, 2, 2), '.flat over a .map returning a .map Seq on an infinite gather';
is-deeply (gather { take $_ for 1..* }).map({ ($_, $_) }).flat.head(4).List,
    (1, 1, 2, 2), '.flat over a .map returning a List on an infinite gather';
is-deeply (gather { take $_ for 1..* }).skip(2).head(3).List, (3, 4, 5),
    '.skip on an infinite gather';
is-deeply (gather { take $_ for 1..* }).pairs.head(2).List, (0 => 1, 1 => 2),
    '.pairs on an infinite gather';
is-deeply (gather { take $_ for 1..* }).map(* + 1).skip(1).head(2).List, (3, 4),
    '.skip over a .map on an infinite gather';
is-deeply (gather { take $_ for 1..* }).rotor(2).head(2).List, ((1, 2), (3, 4)),
    '.rotor on an infinite gather';

# A stage over a finite gather is no lazier than the gather.
my $pairs = (gather { take 1; take 2 }).pairs;
nok $pairs.is-lazy, '.pairs on a gather is not lazy';
is $pairs.elems, 2, '... and counts its elements';
is (gather { take 1; take 2 }).map({ ($_, $_) }).flat.gist, '(1 1 2 2)',
    '.flat over a .map of a finite gather renders its elements';
is (gather { take 1; take 2; take 3 }).skip(*-1).gist, '(3)',
    'a Callable .skip count on a gather';

my $g = gather { take 1; take 2 };
$g.skip(1).List;
throws-like { $g.skip(1).List }, X::Seq::Consumed, 'a stage spends the gather Seq';

my $cached = gather { take 5 };
$cached.cache;
$cached.pairs.List;
is-deeply $cached.pairs.List, (0 => 5,), 'a cached gather stays readable';

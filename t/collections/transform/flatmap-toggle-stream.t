use Test;

# `.flatmap` and `.toggle` read a list without end as far as they are read
# themselves (#24529).

plan 21;

is-deeply (1..*).flatmap({ $_, $_ }).head(3).List, (1, 1, 2), '.flatmap over an endless range';
is-deeply (1..Inf).grep(* %% 2).flatmap({ $_, 1 })[^4], (2, 1, 4, 1), '... over a .grep';
is-deeply gather { for 1..* { take $_ } }.flatmap({ $_ * 2 }).head(2).List, (2, 4), '... over a gather';
is-deeply (1..*).flatmap(-> $a, $b { $a, $b, 0 }).head(5).List, (1, 2, 0, 3, 4), '... two at a time';
is-deeply (1..*).flatmap({ $($_, 7) }).head(2).List, ($(1, 7), $(2, 7)), '... an itemized list stays one';
is-deeply (1..*).flatmap({ ^3 }).head(4).List, (0, 1, 2, 0), '... ranges are flattened';
is-deeply (1..*).flatmap({ last if $_ > 2; $_ }).head(9).List, (1, 2), '... last ends it';
{
    my @a = lazy 1..*;
    is-deeply @a.flatmap(* + 1).head(2).List, (2, 3), '... over a lazy array';
}
{
    my $n = 0;
    my $s = (1..5).flatmap({ $n++; $_ });
    is $n, 0, '.flatmap runs nothing at the call';
    is-deeply $s.head(2).List, (1, 2), '... and gives the elements';
    is $n, 2, '... running the block for those only';
}

is-deeply (1..*).map(* + 1).toggle(* < 3).List, (2,), '.toggle ends when its last condition turns it off';
is-deeply (1..*).toggle(* < 3, * > 5).head(5).List, (1, 2, 6, 7, 8), '... goes on when it is on';
is-deeply (1..*).toggle(* > 3, :off).head(2).List, (4, 5), '... :off';
nok (1..*).toggle(* < 3).is-lazy, '... is not lazy';
{
    my @a = lazy 1..*;
    is @a.toggle(* < 3).join(' '), '1 2', '... over a lazy array';
}
is-deeply (1..10).toggle(* < 3, * > 5, * < 8, * > 8).List, (1, 2, 6, 7, 9, 10), '... over a finite list';
is-deeply (1..10).toggle((* !%% 3) xx *).List, (1..10).toggle(|((* !%% 3) xx 20)).List, '... conditions from an endless list';
is-deeply <a b c d>.toggle({ /b/ }).List, (), '... a regex as the condition';
is-deeply (1..3).toggle.List, (1, 2, 3), '... without conditions';
is-deeply (1..3).toggle(:off).List, (), '... without conditions, off';

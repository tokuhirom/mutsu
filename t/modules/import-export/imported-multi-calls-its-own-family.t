use Test;
use lib $?FILE.IO.parent(3).add('lib');

# An imported `multi` whose body calls its own family finds that family,
# whatever is declared or done where it is called from.
plan 34;

use OwnFamilyCalls;

for 1, 2 -> $call {
    my @a;
    is insert(@a, 1, :force), 0, "a candidate calls another (call $call)";
    is insert(@a, 2, 3, 4, :force), '1+3 4', "two calls deep (call $call)";
    is insert(@a, 5), 'no', "without the call (call $call)";
    is @a.join(' '), '1@0 2@1', "the array was changed (call $call)";
    is count(3), 103, "a family with a proto calls itself (call $call)";
    is again(2), 'int 4..', "samewith (call $call)";
    is again('ab'), 'int 4.. ab', "samewith below a call by name (call $call)";
}

is tally(2), 3, 'a variable of the module is counted up';
is tally('1'), 5, 'also from a block of a candidate';

{
    my multi sub count(Rat $r) { 'rat' }
    is count(2), 102, 'the family extended in a block: the module\'s candidate';
    is count(1.5), 'rat', 'the family extended in a block: the new one';
}

sub hides-it { my sub count($n) { "mine $n" }; count(2) ~ ' ' ~ insert([], 1, :force) }
is hides-it(), 'mine 2 0', 'a sub of the same name in the caller';

is (1, 2).map(&count).join(' '), '101 102', 'as a value';

&count.add_dispatchee(sub (Num $x) { count(1) + $x });
is &count(5e0), 106, 'an added candidate';
is count(2), 102, 'the others after a candidate was added';

{
    my $handle = &count.wrap(-> |c { callsame() + 1000 });
    is count('x'), 1100, 'wrapped after it was called';
    is count('y'), 1100, 'wrapped: the next call too';
    &count.unwrap($handle);
    is count(2), 102, 'unwrapped';
}

is (await (^4).map: { start { my @l; insert(@l, $_, :force) for ^50; @l.elems + count(3) } }).join(' '),
    '153 153 153 153', 'from several threads';

# A family another module extended, and one that is wrapped (after #25915).
{
    use FamilyExtended;
    for 1, 2 -> $call {
        is part([2, 'k']), 'ais', "a candidate calls one another module added ($call)";
        is named-part([2, 'k'], :x(7)), 'ai7s7', "with a named argument ($call)";
    }
}
{
    use FamilyPart;
    is down([2]), 'aiiz', 'before the family is wrapped';
    my $wrapped = 0;
    my $handle = &down.wrap(-> |c { $wrapped++; callsame });
    is down([2]), 'aiiz', 'the wrapped family';
    cmp-ok $wrapped, '>=', 3, 'samewith in a candidate that a candidate called goes through the wrapper';
    &down.unwrap($handle);
    is down([2]), 'aiiz', 'and unwrapped';
}

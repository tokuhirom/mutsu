use Test;

# An enum and a subset are declared at their end: a `#=` inside is not theirs.

plan 9;

enum Inner (
    a => 1, #= one
    b => 2,
);
nok Inner.WHY, '#= in an enum body';

#| lead
enum Lead (
    c => 1, #= one
);
is Lead.WHY.leading, 'lead', '#| before an enum';
nok Lead.WHY.trailing, '... does not make a #= in it trailing';

enum Before (
    #| one
    d => 1,
);
is Before.WHY, 'one', '#| in an enum body';

enum After <e f>; #= after
is After.WHY, 'after', '#= after an enum';

subset Cut of Int #= one
    where * > 1;
nok Cut.WHY, '#= in a subset';

subset Whole of Int where * > 1; #= whole
is Whole.WHY, 'whole', '#= after a subset';

class Around { enum Nested (g => 1, #= one
    h => 2);
}
is Around.WHY, 'one', '#= in an enum documents the class around it';
nok Around::Nested.WHY, '... and not the enum';

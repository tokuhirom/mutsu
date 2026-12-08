use Test;
use lib 't/lib';

# A `multi` in a `unit class` body extends the family its file's top-level
# `use` imported, and the class exports that whole family, as rakudo derives
# the dispatcher there (#20428, ake's `task`).

plan 5;

{
    use UnitClassMultiExtends::Kid;
    is UnitClassMultiExtends::Kid::EXPORT::DEFAULT::<&ucme>.candidates.elems, 2,
        'the exported family holds the imported candidates too';
    # TODO: `&ucme.candidates` read inside the class still counts 1 (#20432).
    is UnitClassMultiExtends::Kid::inside().words.head, 'str',
        'inside the class, a call reaches the imported candidate';
}

{
    use UnitClassMultiExtends;
    is ucme('x'), 'str x', 're-exported family: the imported candidate';
    is ucme(3), 'int 3', 're-exported family: the class candidate';
    is &ucme.candidates.elems, 2, 're-exported family: both candidates';
}

use Test;

plan 10;

my $calls = 0;
subset Positive of Int where * > 0 and ++$calls;
is $calls, 0, 'and short-circuits on the subset type object';
ok 1 ~~ Positive, 'the subset checks its own predicate';
nok -1 ~~ Positive, 'the and tail does not replace the predicate';
is $calls, 0, 'matching the subset does not evaluate the and tail';

{
    my subset Local of Int where * > 0 or ++$calls;
    is $calls, 1, 'or evaluates its right side at the lexical declaration';
    nok -1 ~~ Local, 'the lexical subset is visible after the or tail';
    is $calls, 1, 'matching the lexical subset does not evaluate the or tail';
}

subset Grouped of Str where (.defined and .chars >= 4);
nok 'abc' ~~ Grouped, 'grouping keeps the word logical inside the predicate';
ok 'abcd' ~~ Grouped, 'both grouped conditions can match';

my $inline = subset :: of Int where * > 0 or ++$calls;
is $inline.^refinee, Int, 'an inline subset is the value of the assignment';

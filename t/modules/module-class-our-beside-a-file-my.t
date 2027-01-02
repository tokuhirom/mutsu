use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars');
use ClassOurNames;

# A class with `our` or `my` variables, its role's and the file's, all of the
# same names: each method reads and writes the variables of its own scope.

my @steps = gather {
    sub seen($step) {
        take "$step: $_" for
            WithOur.class-state, WithOur.role-state,
            WithMy.class-state, WithMy.role-state, file-names;
    }
    seen 'start';
    for <class-edit role-edit class-eval role-eval class-set role-set class-edit role-edit> {
        WithOur."$_"();
        seen "our $_";
        WithMy."$_"();
        seen "my $_";
    }
};
my @expected =
    'start: 50 51|k50|50',
    'start: 30 31|k30|30',
    'start: 70 71|k70|70',
    'start: 30 31|k30|30',
    'start: 1 2|k1|1',
    'our class-edit: 50 51 5|k50 z5|51',
    'our class-edit: 30 31|k30|30',
    'our class-edit: 70 71|k70|70',
    'our class-edit: 30 31|k30|30',
    'our class-edit: 1 2|k1|1',
    'my class-edit: 50 51 5|k50 z5|51',
    'my class-edit: 30 31|k30|30',
    'my class-edit: 70 71 5|k70 z5|71',
    'my class-edit: 30 31|k30|30',
    'my class-edit: 1 2|k1|1',
    'our role-edit: 50 51 5|k50 z5|51',
    'our role-edit: 30 31 5|k30 z5|31',
    'our role-edit: 70 71 5|k70 z5|71',
    'our role-edit: 30 31|k30|30',
    'our role-edit: 1 2|k1|1',
    'my role-edit: 50 51 5|k50 z5|51',
    'my role-edit: 30 31 5|k30 z5|31',
    'my role-edit: 70 71 5|k70 z5|71',
    'my role-edit: 30 31 5|k30 z5|31',
    'my role-edit: 1 2|k1|1',
    'our class-eval: 50 51 5 8|e8 k50 z5|59',
    'our class-eval: 30 31 5|k30 z5|31',
    'our class-eval: 70 71 5|k70 z5|71',
    'our class-eval: 30 31 5|k30 z5|31',
    'our class-eval: 1 2|k1|1',
    'my class-eval: 50 51 5 8|e8 k50 z5|59',
    'my class-eval: 30 31 5|k30 z5|31',
    'my class-eval: 70 71 5 8|e8 k70 z5|79',
    'my class-eval: 30 31 5|k30 z5|31',
    'my class-eval: 1 2|k1|1',
    'our role-eval: 50 51 5 8|e8 k50 z5|59',
    'our role-eval: 30 31 5 8|e8 k30 z5|39',
    'our role-eval: 70 71 5 8|e8 k70 z5|79',
    'our role-eval: 30 31 5|k30 z5|31',
    'our role-eval: 1 2|k1|1',
    'my role-eval: 50 51 5 8|e8 k50 z5|59',
    'my role-eval: 30 31 5 8|e8 k30 z5|39',
    'my role-eval: 70 71 5 8|e8 k70 z5|79',
    'my role-eval: 30 31 5 8|e8 k30 z5|39',
    'my role-eval: 1 2|k1|1',
    'our class-set: 6 51 5 8|e8 k50 s6 z5|6',
    'our class-set: 30 31 5 8|e8 k30 z5|39',
    'our class-set: 70 71 5 8|e8 k70 z5|79',
    'our class-set: 30 31 5 8|e8 k30 z5|39',
    'our class-set: 1 2|k1|1',
    'my class-set: 6 51 5 8|e8 k50 s6 z5|6',
    'my class-set: 30 31 5 8|e8 k30 z5|39',
    'my class-set: 6 7|s6|6',
    'my class-set: 30 31 5 8|e8 k30 z5|39',
    'my class-set: 1 2|k1|1',
    'our role-set: 6 51 5 8|e8 k50 s6 z5|6',
    'our role-set: 6 7|s6|6',
    'our role-set: 6 7|s6|6',
    'our role-set: 30 31 5 8|e8 k30 z5|39',
    'our role-set: 1 2|k1|1',
    'my role-set: 6 51 5 8|e8 k50 s6 z5|6',
    'my role-set: 6 7|s6|6',
    'my role-set: 6 7|s6|6',
    'my role-set: 6 7|s6|6',
    'my role-set: 1 2|k1|1',
    'our class-edit: 6 51 5 8 5|e8 k50 s6 z5|7',
    'our class-edit: 6 7|s6|6',
    'our class-edit: 6 7|s6|6',
    'our class-edit: 6 7|s6|6',
    'our class-edit: 1 2|k1|1',
    'my class-edit: 6 51 5 8 5|e8 k50 s6 z5|7',
    'my class-edit: 6 7|s6|6',
    'my class-edit: 6 7 5|s6 z5|7',
    'my class-edit: 6 7|s6|6',
    'my class-edit: 1 2|k1|1',
    'our role-edit: 6 51 5 8 5|e8 k50 s6 z5|7',
    'our role-edit: 6 7 5|s6 z5|7',
    'our role-edit: 6 7 5|s6 z5|7',
    'our role-edit: 6 7|s6|6',
    'our role-edit: 1 2|k1|1',
    'my role-edit: 6 51 5 8 5|e8 k50 s6 z5|7',
    'my role-edit: 6 7 5|s6 z5|7',
    'my role-edit: 6 7 5|s6 z5|7',
    'my role-edit: 6 7 5|s6 z5|7',
    'my role-edit: 1 2|k1|1';

is-deeply @steps, @expected, 'every variable after every step';

is Untyped.typed-role, '3 4 5', "a role's typed array";
is Untyped.typed-class, '7 8 c', "the class's array has no type";
is typed-file, '1 2 f', "the file's array has no type";

my $before = file-names;
for 1..3 {
    is rw-argument, 66, "a routine's scalar as an `is rw` argument, $_";
    is rw-argument-in-block, 66, "a block's, $_";
    is listed-store, 8, "a list assignment to a block's scalar, $_";
    is block-store, 51, "an edit of a block's scalar, $_";
}
is file-names, $before, "the file's scalar is unchanged";

done-testing;

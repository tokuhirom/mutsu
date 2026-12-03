use Test;

# #20079: `CORE::` lists the setting's routines as `&name`, and a routine the
# setting provides can be taken as a value (`&bag`, `.map(&gist)`). The "Did
# you mean" suggestions walk the same names. Checked against rakudo.

plan 12;

my @keys = CORE::.keys;
my @names = <&bag &mix &set &pair &hash &item &list &slip &kv &gist &zip &cross>;
ok @names.all ∈ @keys, 'CORE:: lists the setting routines';
ok <&first &head &classify>.all ∈ @keys, '... and the ones it listed before';

is-deeply &bag(1, 1, 2), (1, 1, 2).Bag, '&bag is the bag routine';
is-deeply CORE::<&bag>(1, 2), (1, 2).Bag, 'CORE::<&bag> is the same routine';
is-deeply (1, 2).map(&gist).List, ('1', '2'), '&gist maps';
is-deeply &zip((1, 2), (3, 4)).List, ((1, 3), (2, 4)), '&zip';
is-deeply &cross((1, 2), (3,)).List, ((1, 3), (2, 3)), '&cross';
is &chrs(65, 66), 'AB', '&chrs';
is &expmod(4, 2, 5), 1, '&expmod';
is &log2(8), 3, '&log2';
is &await(Promise.kept(3)), 3, '&await';

try EVAL q[bar()];
ok $!.message.contains("Did you mean") && $!.message.contains("'bag'"),
    'the suggestions reach the setting routines';

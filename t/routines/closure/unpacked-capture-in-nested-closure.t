use Test;

# The `|c` of an unpacked loop parameter is a variable of the loop's block, and
# the closures nested in it see it.
plan 6;

sub call($, &k) { k() }

my @got;
call 'outer', {
    for { :m(1), :w(2) }, { :m(3) } -> % (:$m!, |c) {
        call 'inner', { @got.push: c };
    }
};
is-deeply @got, [\(:w(2)), \()], 'a Hash taken apart';

@got = ();
call 'outer', {
    for [1, 2], [3, 4] -> @ ($a, |c) { call 'inner', { @got.push: c } }
};
is-deeply @got, [\(2), \(4)], 'an Array taken apart';

my @later;
for [1, 2], [3, 4] -> @ ($a, |c) { @later.push: { c } }
is-deeply @later.map({ .() }).List, (\(2), \(4)), 'each closure keeps its own';

my \c = 9;
for ([1, 2],) -> @ ($a, |c) { is-deeply c, \(2), 'it hides an outer term' }
is c, 9, 'and leaves that one alone';
throws-like { for ([1, 2],) -> @ ($a, |c) { c = 5 } }, X::Assignment::RO, 'it is read-only';

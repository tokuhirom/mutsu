use Test;

plan 7;

sub outer($x, $recurse) {
    my sub read() { $x }
    my sub through-sibling() { read() }
    if $recurse {
        is outer($x + 100, False), $x + 100,
            'the recursive declaration reads its own activation';
    }
    through-sibling()
}

is outer(11, True), 11,
    'the outer activation survives a newer recursive declaration';
is outer(23, False), 23,
    'a later call binds a fresh declaring activation';

sub with-shadow($x) {
    my sub read-shadow() { $x }
    my sub caller() { my $x = 999; read-shadow() }
    caller()
}
is with-shadow(31), 31,
    'a sibling call skips the caller same-named lexical';
is with-shadow(47), 47,
    'a later shadowing call does not reuse the earlier cell';

sub maker($x) { my sub captured() { $x }; &captured }
my &first = maker(5);
my &second = maker(6);
is first(), 5, 'a code value keeps its earlier declaring activation';
is second(), 6, 'a later code value keeps its own declaring activation';

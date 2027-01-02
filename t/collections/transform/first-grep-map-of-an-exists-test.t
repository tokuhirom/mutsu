use Test;

# Blocks whose only use of the topic is `%h{$_}:exists` or `@a[$_]:exists`.
# Each is run twice, since the second call may take another route.

plan 18;

class Tied is Hash {
    method EXISTS-KEY($k) { $k > 1 }
}

sub check() {
    my %h = 1 => 'one', 2 => Any;
    my @holes; @holes[2] = 'x';
    my @ids = 2, 5, 1;

    is-deeply @ids.grep({ %h{$_}:exists }).List, (2, 1), 'grep';
    is-deeply @ids.grep({ %h{$_}:!exists }).List, (5,), 'grep, negated';
    is-deeply @ids.map({ @holes[$_]:exists }).List, (True, False, False), 'map over an array';
    is @ids.first({ %h{$_}:!exists }), 5, 'first';
    is-deeply @ids.map({ %h{$_}:exists:p }).elems, 3, 'with another adverb';

    my %tied is Tied;
    is-deeply @ids.grep({ %tied{$_}:exists }).List, (2, 5), 'a class with its own EXISTS-KEY';

    $_ = 9 for @ids.grep({ %h{$_}:exists });
    is-deeply @ids, [9, 5, 9], 'the elements grep answers can still be assigned';

    my %gone = 9 => 'a', 5 => 'b';
    is-deeply @ids.map({ %gone{$_}:exists:delete }).List, (True, True, False), 'with :delete';
    is %gone.elems, 0, 'and it deletes';
}

check() for ^2;

use Test;

# `return` in a LEAVE does not replace a return that is on its way to a routine
# further out.
plan 6;

sub inner(&code) { LEAVE return 2; code() }
sub outer($v) { my $r = inner({ return $v }); "inner gave $r" }
is outer(1), 1, 'the block returns from the outer routine';
is outer(3), 3, '... on a second call';
is outer(5), 5, '... and on a third';
is inner({ 1 }), 2, 'a routine that just ends takes the LEAVE value';

sub direct { LEAVE return 2; return 1 }
is direct(), 2, "its own return is replaced";

sub nested($v) {
    my sub s(&code) { { LEAVE return 2; code() }; 5 }
    my $r = s({ return $v });
    "s gave $r"
}
is (1, 2, 3).map({ nested($_) }).join(' '), '1 2 3', 'a LEAVE of a bare block';

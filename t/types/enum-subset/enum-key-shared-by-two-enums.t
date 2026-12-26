use Test;

# A key that two enums of one scope declare names neither, in a closure or
# a method inside that scope too.
plan 4;

{
    my enum S1 <a b c>;
    my enum S2 <b c d>;
    my $c = { b };
    throws-like { $c().Int }, X::PoisonedAlias, 'in a closure', alias => 'b';
    my $keys = { (a, S1::b, S2::b, d) };
    is $keys().map(*.Int).join(' '), '0 1 0 2', 'the other keys and the full names work';
}

class K {
    my enum T1 <k l>;
    my enum T2 <l m>;
    method shared { l }
    method full { (k, T1::l, T2::l, m) }
}
throws-like { K.shared.Int }, X::PoisonedAlias, 'in a method', alias => 'l';
is K.full.map(*.Int).join(' '), '0 1 0 1', '... which has the other names';

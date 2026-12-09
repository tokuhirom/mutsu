use v6;
use Test;

# A value-form BEGIN in a role body (`my $t = BEGIN ...`) keeps what it leaves
# in the unit's variables, as the same BEGIN in a class body or a routine
# does: the role body runs per composition, never at the unit's level, so its
# replay is lifted to the prologue (#20555).

plan 4;

{
    my @i;
    role L1 { my $t = BEGIN do { @i.push(1); 5 } }
    is @i.elems, 1, 'a role body\'s value-form BEGIN keeps its push to a unit array';
}

{
    my @i;
    role L2 { say BEGIN do { @i.push(1); "" } }
    is @i.elems, 1, '... in any statement of the role body';
}

{
    my @i;
    role L3 { my $t = BEGIN do { @i.push(1); 5 }; method t { $t } }
    class C3 does L3 { }
    is @i.elems, 1, 'a composed role does not run it again';
    is C3.new.t, 5, 'the role body\'s variable holds the value';
}

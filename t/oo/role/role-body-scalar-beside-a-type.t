use Test; plan 2;
# The role body's own `$Local` is read, not a type `Local`, also when the
# composing class declares a `$Local` of its own.
{
    role OwnLocal {
        my $Local = 'scalar';
        my class Local { }
        method scalar { $Local ~ ' ' ~ Local.^shortname }
    }
    class TakesOwnLocal does OwnLocal { my $Local = 3; }
    is TakesOwnLocal.scalar, 'scalar Local', "a role body's scalar beside its type of that name";

    class Outside { }
    role ShadowsOutside {
        my $Outside = 'scalar';
        method scalar { $Outside ~ ' ' ~ Outside.^shortname }
    }
    class TakesShadow does ShadowsOutside { my $Outside = 3; }
    is TakesShadow.scalar, 'scalar Outside', "a role body's scalar beside an outer type of that name";
}

use Test;

# ADR-11276 §9.223: `Mu.CREATE` is a row. A plain call reaches it through the
# receiver's MRO, as `Mu.new` and `Mu.bless`; a user `CREATE` that defers
# with `callsame`/`nextsame` ends at it, where it answered `Any` before.
# Expectations are rakudo 2026.11's.

plan 13;

class B { has $.y = 3 }

{
    my $b = B.CREATE;
    isa-ok $b, B, 'CREATE on a type object allocates an instance';
    nok $b.y.defined, 'without running the attribute defaults';
    isa-ok B.new.CREATE, B, 'CREATE on an instance allocates a fresh one';
    my $m = 'CREATE';
    isa-ok B."$m"(), B, 'CREATE through a dynamic name';
}

isa-ok Int.CREATE, Int, 'CREATE on a built-in type';

class A {
    has $.x = 5;
    has @.log;
    method CREATE { my $o = callsame; $o }
}
{
    my $a = A.CREATE;
    isa-ok $a, A, "callsame from a user CREATE reaches Mu's";
    nok $a.x.defined, 'the deferred allocation runs no defaults';
}

class N {
    method CREATE { nextsame }
}
isa-ok N.CREATE, N, "nextsame from a user CREATE reaches Mu's";

class Own {
    method CREATE { 'own' }
}
is Own.CREATE, 'own', "a class's own CREATE wins";

class U is repr('Uninstantiable') { }
throws-like { U.CREATE }, Exception, 'an Uninstantiable type refuses CREATE';

class P is B { }
isa-ok P.CREATE, P, 'a subclass allocates its own class';

{
    my $o = B.CREATE;
    my $o2 = B.CREATE;
    ok $o !=== $o2, 'each CREATE is a new object';
}

ok B.^can('CREATE'), 'the method is visible to .^can';

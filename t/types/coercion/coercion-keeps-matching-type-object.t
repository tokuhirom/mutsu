use Test;

# A type object that already is of a coercion type's target type is passed as
# it is, as an instance is (#23677). Measured on rakudo 2026.11.

plan 6;

{
    my class Kid { ... }
    my class Co {
        method Kid { Kid.new }
        method inv(Kid(Co) \SELF:) { SELF }
    }
    my class Kid is Co { }
    sub f(Kid(Co) $k) { $k }

    is-deeply Kid.inv, Kid, 'a coercion type on the invocant keeps the target type object';
    is-deeply f(Kid), Kid, 'so does one on a parameter';
    ok f(Co).defined, 'another type object goes through the method';
    isa-ok f(Co), Kid, '... which gives the target';
}
{
    my class S is Str { method Str { 'foo' } }
    sub f(Str() $s) { $s }
    is-deeply f(S), S, 'a subclass of a core target stays too';
    my class C { method Str { 'foo' } }
    is f(C), 'foo', 'an unrelated class is converted';
}

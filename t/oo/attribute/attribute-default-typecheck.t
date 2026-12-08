use Test;

plan 16;

# An attribute initializer that can NEVER satisfy the constraint — a *defined*
# value of the wrong type, or any defined value for a `:U` — is rejected when
# the class is declared, as X::TypeCheck::Attribute::Default.

throws-like 'class AD1 { has Int $.n = "str" }', X::TypeCheck::Attribute::Default,
    message => q{Can never assign default value "Str" to attribute '$!n', it expects: "Int"},
    'a defined default of the wrong type is rejected at declaration';

throws-like 'class AD2 { has Int:D $.n = "str" }', X::TypeCheck::Attribute::Default,
    message => q{Can never assign default value "Str" to attribute '$!n', it expects: "Int:D"},
    'the smiley is part of the expected type';

throws-like 'class AD3 { has Int:U $.n = 5 }', X::TypeCheck::Attribute::Default,
    message => q{Can never assign default value "Int" to attribute '$!n', it expects: "Int:U"},
    'a defined default can never satisfy :U';

# `got` and `expected` are the type names, as Strs (rakudo 2026.11).
{
    try EVAL 'class AD4 { has Int $.n = "str" }';
    is-deeply ($!.got, $!.expected), ('Str', 'Int'), 'got and expected are type names';
}

# A default computed at construction is an ordinary assignment there.
{
    sub five { 5 }
    class AD5 { has Int:U $.n = five() }
    throws-like { AD5.new }, X::TypeCheck::Assignment,
        message => 'Type check failed in assignment to $!n; expected Int:U but got Int (5)',
        'a defined computed default under :U fails at construction';
}

# `is default` keeps reporting the value.
throws-like 'class AD6 { has Int $!a is default("foo") }', X::TypeCheck::Attribute::Default,
    got => 'foo', 'an `is default` value is reported as given';

# A default that is a TYPE OBJECT the constraint can never accept is rejected
# at declaration too (rakudo 2026.11 and later).

throws-like 'class BD1 { has Int:D $.n = Int }', X::TypeCheck::Attribute::Default,
    'a type-object default under :D is rejected at declaration';

throws-like 'class BD2 { has Str:D $.n = Int }', X::TypeCheck::Attribute::Default,
    'a type object of an unrelated type is rejected at declaration';

# `Nil` assigned to a typed attribute resets it to the type object, exactly as
# it does for a typed variable — so the reported `got` is the declared type.
class BD3 { has Str:D $.n = Nil }
throws-like { BD3.new }, X::TypeCheck::Assignment,
    message => 'Type check failed in assignment to $!n; expected Str:D but got Str (Str) (perhaps Nil was assigned to a :D which had no default?)',
    'a Nil default under :D reports the type object it reset to';

class BD4 { has Str $.n = Nil }
is BD4.new.n.^name, 'Str', 'a Nil default on a plain typed attribute reads as the type object';

class BD5 { has $.m = Nil }
is BD5.new.m.^name, 'Any', 'and as Any when the attribute is untyped';

# Defaults that DO satisfy their constraint keep working.
class OK1 { has Int:D $.n = 5 }
is OK1.new.n, 5, 'a satisfying :D default is untouched';

class OK2 { has Int:U $.n = Int }
is OK2.new.n.^name, 'Int', 'a type-object default satisfies :U';

# A constructor argument is an assignment, not an attribute default. This
# distinction applies to both ordinary and required `:U` attributes.
class ProvidedU { has Int:U $.n }
throws-like { ProvidedU.new(n => 3) }, X::TypeCheck::Assignment,
    message => 'Type check failed in assignment to $!n; expected Int:U but got Int (3)',
    'a defined constructor argument fails the :U assignment check';

class RequiredU { has Int:U $.n is required }
throws-like { RequiredU.new(n => 3) }, X::TypeCheck::Assignment,
    message => 'Type check failed in assignment to $!n; expected Int:U but got Int (3)',
    'a required :U attribute also checks a provided defined value';
is RequiredU.new(n => Int).n, Int, 'a type-object constructor argument satisfies :U';

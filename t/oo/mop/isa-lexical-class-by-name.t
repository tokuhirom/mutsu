use Test;

plan 4;

# isa by name
{
    my class FooA { }
    my class FooB is FooA { }
    ok FooB.isa('FooA'), '`.isa` finds a lexical class by its name';
    ok FooB.new.isa('FooB'), 'also on an instance';
    nok FooA.isa('FooB'), 'but not a subclass';
}
ok Int.isa('Cool'), 'and a core class by its name';

use Test;
use lib 't/lib';

# A class or role declared under a core type's name is a type of its own: the
# values of the core type are none of its instances (#23539).

plan 54;

{
    class Range { method elems { 99 }; method who { 'mine' } }
    is (1..2).elems, 2, 'a core value keeps its own methods';
    nok (1..2) ~~ Range, 'and is no instance of the class';
    nok (1..2).can('who'), 'nor does it have the class\'s methods';
    is Range.new.elems, 99, 'an instance has the class\'s';
    ok Range.new ~~ Range, 'and matches it';
    is Range.^name, 'Range', '.^name';
    is Range.gist, '(Range)', '.gist';
    is Range.raku, 'Range', '.raku';
    is GLOBAL::Range.who, 'mine', 'GLOBAL::';
    is OUR::Range.who, 'mine', 'OUR::';
    is ::('Range').who, 'mine', 'a symbolic name';
    ok GLOBAL::Range === Range, 'the same type';
    ok (1..2) ~~ CORE::Range, 'CORE:: is the core type';
    sub takes(Range $r) { $r.who }
    is takes(Range.new), 'mine', 'a parameter of the type';
    my $core = 1..2;
    dies-ok { takes($core) }, '... refuses the core value';
    my Range $x .= new;
    is $x.who, 'mine', 'a variable of the type';
    dies-ok { $x = $core }, '... refuses the core value';
    class Sub-Range is Range { }
    is Sub-Range.new.who, 'mine', 'a subclass';
    is Sub-Range.^mro.map(*.^name).List, <Sub-Range Range Any Mu>, 'its MRO';
    is EVAL('Range.who'), 'mine', 'EVAL sees it';
    is (1..2).map({ Range.who }).List, <mine mine>, 'so does a closure';
}
{
    class Str { method who { 1 } }
    is 'abc'.chars, 3, 'class Str: a string is a core one';
    nok 'abc' ~~ Str, '... and does not match';
    nok 'abc'.can('who'), '... or have its methods';
}
{
    class Match { has $.a; method who { 1 } }
    'xay' ~~ /a/;
    is $/.Str, 'a', 'class Match: $/ is the core one';
    nok $/ ~~ Match, '... and does not match';
    is $/.^name, 'Match', '... though both have the name';
    is Match.new(:a(5)).a, 5, 'an instance';
}
{
    class Exception { method who { 1 } }
    try die 'x';
    is $!.^name, 'X::AdHoc', 'class Exception: a core exception';
    nok $! ~~ Exception, '... does not match';
    is $!.message, 'x', '... and works';
}
{
    role Real { method who { 'my role' } }
    class C does Real { }
    is C.new.who, 'my role', 'a role: composed';
    ok C ~~ Real, '... and matched';
    nok 1.5 ~~ Real, 'a core value does not do it';
    is 1.5 + 1, 2.5, '... and works';
}
# The same declarations at the unit's top level.
class Seq { method who { 'mine too' } }
class Child is Seq { }
role Numeric { method who { 'mine as well' } }
class Doer does Numeric { }
{
    is Child.new.who, 'mine too', 'a class at the top level: inherited';
    is-deeply Child.^mro.map(*.^name).list, ('Child', 'Seq', 'Any', 'Mu'), '... from it alone';
    is (1, 2).Seq.^name, 'Seq', '... and the core class is still there';
    is Doer.new.who, 'mine as well', 'a role at the top level: composed';
}
{
    use CoreNamed::Types;
    is Range.who, 'mine', 'a module\'s class is seen by its user';
    ok make-range() ~~ Range, '... and is one type for both';
    ok is-range(Range.new), '... in the module too';
    nok is-range(1..2), '... which does not take a core value for one';
}
{
    use CoreNamed::Far;
    is far(), 'mine', 'a module that uses such a module';
}
{
    my sub names(\type) { type.^mro.map(*.^name).join(' ') }
    grammar Grammar { method mine { 'mine' } }
    grammar OfCore { token TOP { \d+ } }
    grammar OfOurs is Grammar { token TOP { \d+ } }
    is names(OfCore), 'OfCore Grammar Match Capture Cool Any Mu', 'a grammar inherits the core Grammar by default';
    ok OfCore.parse('12'), '... and parses';
    is names(OfOurs) ~ ' ' ~ OfOurs.mine, 'OfOurs Grammar Grammar Match Capture Cool Any Mu mine', '... and the program\'s when it says so';
}

# An inner declaration of a name that is taken outside of its block.
is EVAL('my role Iterator { method x { 7 } }; { class Iterator does Iterator { }; Iterator.new.x }'), 7,
    'a class composes the outer role it is named after';
is EVAL('my class Iterable { method x { 7 } }; my $in = do { class Iterable { method x { 8 } }; Iterable.x }; $in ~ Iterable.x'), '87',
    'a class in a block shadows the outer one';
is EVAL('my class Zork { method x { 1 } }; my $in; BEGIN { my class Zork { method x { 2 } }; $in = Zork.x }; $in ~ Zork.x'), '21',
    'and so does one in a BEGIN block';
lives-ok { EVAL 'my role Zork { }; INIT { my class Zork { } }' }, 'or in an INIT block';
throws-like 'my class Iterator { }; class Foo does Iterator { }', X::Composition::NotComposable,
    message => 'Iterator is not composable, so Foo cannot compose it';
{
    use VersionedCoreNamed;
    is VersionedCoreNamed::Range.who, 'versioned', 'a unit module with a version keeps its types';
    is VersionedCoreNamed::Grammar.parse('a').Str, 'a', 'and its grammar';
}

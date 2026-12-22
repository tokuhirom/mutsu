use v6;
use lib 't/lib';
use Test;
use RoleKindDeclarators;

# A package declarator whose metaclass is a role or grammar metaclass runs that
# metaclass's own methods for what the declaration declares (#9926).

plan 21;

role Plain { }

# Every declaration below is built while the unit compiles.
BEGIN how-log;

logged-role Counted does Plain {
    has $.start = 3;
    has $!seen;
    method count { $!start }
    submethod gist-it { 'sub' }
    multi method pick(Int) { 'int' }
    multi method pick(Str) { 'str' }
    method !hidden { 'private' }
    method reveal { self!hidden }
}
my $built = BEGIN how-log;
is $built, ('new_type Counted', 'add_role Plain',
    'add_attribute $!start', 'add_attribute $!seen',
    'add_method count', 'add_method gist-it',
    'add_multi_method pick', 'add_multi_method pick',
    'add_private_method hidden', 'add_method reveal', 'compose Counted').join('; '),
    'the HOW receives each part of the role, in written order, and composes it once';

class UsesCounted does Counted { }
my $counted = UsesCounted.new;
is $counted.count, 3, 'a method and an attribute of the role work in its composer';
is $counted.pick(1) ~ $counted.pick('a'), 'intstr', 'so do its multi candidates';
is $counted.reveal, 'private', 'and its private method';
ok $counted ~~ Plain, 'and the role it does';
is Counted.^candidates[0].HOW.^name, 'LoggingRoleHOW', "the declaration's HOW is the declarator's";
is Counted.HOW.^name, 'Perl6::Metamodel::ParametricRoleGroupHOW', 'the group keeps the core one';

logged-role Boxed[::T] { method of-type { T.^name } }
logged-role Boxed[::T, ::U] { method of-type { T.^name ~ U.^name } }
is (BEGIN how-log),
    'new_type Boxed; add_method of-type; compose Boxed; new_type Boxed; add_method of-type; compose Boxed',
    'each declaration of a parameterized role is built on its own';
class UsesBoxed does Boxed[Int, Str] { }
is UsesBoxed.new.of-type, 'IntStr', 'the right one is composed';

sub enter {
    logged-role Inner { method in { 'in' } }
    (class :: does Inner { }).new.in
}
my $inner = BEGIN how-log;
is $inner, 'new_type Inner; add_method in; compose Inner', 'a role in a routine is built once';
is enter() ~ enter(), 'inin', 'the role works on every entry';
is how-log, '', 'entering the routine does not build it again';

extended-role Extended { method wrapped { 'w' } }
class UsesExtended does Extended { }
is UsesExtended.new.wrapped, '<w>', 'a wrap in `add_method` reaches the composer';
is UsesExtended.new.extra, 'extra <w>', 'so does a method the HOW adds';
is UsesExtended.new(added => 7).added, 7, 'and an attribute it adds';

tagged-grammar Letters { token TOP { <[a..z]>+ } }
is Letters.parse('abc').Str, 'abc', 'a declarator with a GrammarHOW declares a grammar';
is Letters.HOW.tag, 'tagged', '... with that HOW';

# A bare block is parsed twice; what stands in it is declared once.
{
    logged-class InBlock { method b { 'b' } }
    is InBlock.b, 'b', 'a class of a declarator in a bare block';
}
is (BEGIN how-log), 'new_type InBlock', '... is built once';
{
    use RoleKindDeclarators;
    BEGIN my $runs++;
    is $runs, 1, 'a BEGIN beside a `use` that brings a declarator runs once';
    logged-role BlockUse { }
    is how-log, 'new_type BlockUse; compose BlockUse', '... and so is a role built';
}

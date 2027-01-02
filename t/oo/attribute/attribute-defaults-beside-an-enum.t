use Test; use lib $?FILE.IO.parent(3).child('lib');
# A module's names, used by a program that has an enum value of the name.
enum EP (KV => 74);
use DefaultsBesideConstants; use ConstantsOfAnotherBody;
plan 46;

for 1..2 -> $round {
    my $m = DefaultsBesideConstants::Nearer::M.new;
    is $m.subst, 'a56b', "the parameter of a block, in S/// ($round)";
    is $m.match, 57, "a sigilless variable, in a regex ($round)";
    is $m.plain, 58, "the parameter of a block ($round)";
    is $m.import, 7, "an import ($round)";
    is $m.sigilless, '60,61', "a sigilless variable, in a block ($round)";
    is $m.constant, '61,62', "a constant, in a block ($round)";
    is $m.sub, 63, "the parameter of a sub ($round)";
    is $m.package, 3, "the package's constant ($round)";
    is $m.m, 'a56b', "in a method ($round)";
    is DefaultsBesideConstants::Nearer::C.new.subst, 'a66b', "the default of a role ($round)";
    is $DefaultsBesideConstants::Nearer::package, 'a61b', "a statement of a package ($round)";
    is $DefaultsBesideConstants::Nearer::made, 62, "a regex in one ($round)";

    is (DefaultsBesideConstants::Imports::sb(), DefaultsBesideConstants::Imports::In::h(),
        DefaultsBesideConstants::Imports::In.g, DefaultsBesideConstants::Imports::In::o()),
        (7, 7, 7, 7), "an imported constant ($round)";
    is (DefaultsBesideConstants::Imports::In::own(), DefaultsBesideConstants::Imports::Has::h()),
        (9, 11), "an enum of the module ($round)";

    my $o = DefaultsBesideConstants::Objects::M.new;
    is-deeply ($o.j, $o.k, $o.l), ($[4], $[4], [[4],]), "a constant that holds an array ($round)";
    is DefaultsBesideConstants::Objects::Child.new.k, [4], "in a subclass ($round)";
    is (.j, .k given DefaultsBesideConstants::Objects::C.new), ([4], [4]), "in a role ($round)";
    is @DefaultsBesideConstants::Objects::loop.map({ .j, .k }), ((1, 1), (2, 2)), "a loop variable ($round)";
    is (.j, .k given DefaultsBesideConstants::Objects::N.new), ([6], [6]), "a constant of a block ($round)";
    is ((1, 2).map({ DefaultsBesideConstants::Objects::f($_) }).map({ .j, .k })), ((1, 1), (2, 2)),
        "the parameter of a routine ($round)";
    is (.j, .k given DefaultsBesideConstants::Sigilless::M.new), ([3], [3]), "a sigilless variable of a package ($round)";
    is ConstantsOfAnotherBody::Without::evaluated(), 'KV', "not what another body imports ($round)";
    is (ConstantsOfAnotherBody::With::plain(), ConstantsOfAnotherBody::With::evaluated()), (7, 7),
        "the body that imports it ($round)";
}

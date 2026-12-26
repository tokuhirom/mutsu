# Fixture for t/modules/import-export/exporthow-stub-is-not-composed.t (#24730): a
# declarator whose HOW adds a role in `compose` and then calls a method that
# takes only a type doing that role, as Red's `model` does.
role StubHowRole { method greet { "hello" } }
class StubHowLog { our @composed }
class StubHow is Metamodel::ClassHOW {
    method compose(Mu \type) {
        @StubHowLog::composed.push: type.^name;
        self.add_role: type, StubHowRole unless type ~~ StubHowRole;
        self.Metamodel::ClassHOW::compose(type);
        type.^check-composed;
        type
    }
    method check-composed(StubHowRole:U \type) { }
}
my package EXPORTHOW { package DECLARE { constant stubby = StubHow } }

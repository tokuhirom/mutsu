unit module ClassLexicalsInModule;
my $c = 100;
our sub file-c is export { $c }
class OwnMy is export {
    my $c = 5;
    method made { $c }
    method set { $c = 6; $c }
    method inc { $c++; (-> { $c += 10 })(); $c }
    method evaled { EVAL q[$c] }
    class Inner { method seen { $c } }
}
class OwnOur is export { our $c = 70; method inc { $c++; $c }; our sub add { $c = $c + 5; $c } }
class OwnNone is export { method inc { $c++; $c } }
role OwnRole is export { my $c = 8; method role-inc { $c++; $c } }
class Does does OwnRole is export { }
class Subs is export { my $c = 5; our sub made { $c }; our sub inc { $c++; $c } }

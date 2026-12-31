my $c = 100;
sub plain-file-c is export { $c }
class PlainOwnMy is export { my $c = 5; method made { $c }; method set { $c = 6; $c } }
class PlainOwnOur is export { our $c = 70; method inc { $c++; $c } }

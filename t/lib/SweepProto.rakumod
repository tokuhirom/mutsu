unit module SweepProto;

constant size = 256;
my $floor = 2;
sub half($n) { $n div 2 }

our proto check($s where size div 4, $) {*}
multi check($s, Int $n) { "int $n" }
multi check($s, Str $n) { samewith($s, $n.chars) }

our sub ask($s) { check($s, 3) }

our proto low($s where { $_ > $floor }) {*}
multi low($s) { "above $floor" }

our proto halved($s where half(size)) {*}
multi halved($s) { 'half' }

enum Field (:Severity(86), :Code(67));

our class Note {
    has Str %.values{Field} is required;
}

our class Any-Note {
    has %.values{Field};
}

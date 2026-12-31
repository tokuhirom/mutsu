use Test;

# A match that is only asked for its truth, or stored, keeps its captures.

plan 14;

class C {
    has $.s;
    method so-it   { so $!s ~~ /b(.)/ }
    method not-it  { !($!s ~~ /b(.)/) }
    method capture { so $!s ~~ /b(.)/; ~$0 }
    method stored  { my $m = $!s ~~ /b(.)/; $m ?? ~$m[0] !! 'none' }
}
my $hit = C.new(s => 'abc');
my $miss = C.new(s => 'xyz');
my %seen;
for ^400 {
    %seen{"so {$hit.so-it} {$miss.so-it}"}++;
    %seen{"not {$hit.not-it} {$miss.not-it}"}++;
    %seen{"capture {$hit.capture}"}++;
    %seen{"stored {$hit.stored} {$miss.stored}"}++;
}
is %seen{'so True False'}, 400, 'so of a match';
is %seen{'not False True'}, 400, '! of a match';
is %seen{'capture c'}, 400, '$0 after so';
is %seen{'stored c none'}, 400, 'a stored match';

my $m = 'xaby' ~~ /a(b)$<rest>=(.)/;
$m = $m;
is $m.from, 1, 'a match stored over itself keeps its place';
is ~$m<rest>, 'y', '... and its named capture';
my $b = ?$m;
isa-ok $b, Bool, '? answers a Bool';
is $m.list.elems, 1, '... and the match can be read afterwards';
my @a = 1, 2;
my $x = @a;
$x = 'q' ~~ /q/;
is ~$x, 'q', 'a match stored over an Array';
$x = @a;
is $x.elems, 2, '... and the Array over the match';

# A grammar's own Bool still answers.
grammar Never { token TOP { a }; method Bool { False } }
my $g = Never.subparse('a');
is so $g, False, 'so asks the Bool of a grammar';
is !$g, True, '! asks it too';
grammar Plain { token TOP { a } }
is so Plain.parse('a'), True, 'a grammar without one';
is so Plain.parse('b'), False, '... that does not match';

use Test;

# A hot method whose compiled body hands over to the interpreter part-way
# still owns its variables when a caller's loop variable has the same name
# (#24421).

plan 3;

sub three(--> List:D) { my $y = 1; my $d = 3; ($y, 2, $d) }
sub total(Int:D $y, Int:D $m, Int:D $d --> Int:D) { $y + $m + $d }
class Stamp {
    has Int:D $.hour = 1;
    method off { 5 }
    method parts(--> List:D) { three() }
    method seconds(--> Rat:D) {
        my ($y, $m, $d) = self.parts;
        my Int $days = total($y, $m, $d) - 4;
        my Int $secs = $days * 86400 + $.hour * 3600 - self.off;
        $secs + ($.hour / 1_000)
    }
}

my $sum = 0;
lives-ok { for 1..300 -> $y { $sum += Stamp.new.seconds } }, 'the method assigns to its own $y';
is $sum, 300 * Stamp.new.seconds, 'with the same answer every time';
throws-like { for 1..3 -> $y { Stamp.new.seconds; $y = 4 } }, Exception,
    'and the loop variable stays readonly';

use Test;

# A loop whose body calls with arguments changes from the fast tier to the
# speed tier after 5,000 iterations, one without such calls after 1,000. The
# result must not depend on which side of the change an iteration runs.
plan 6;

class Acc {
    has Int $.n = 0;
    method add(Int $x) { $!n += $x; self }
    method pick(Int $x, :$neg) { $neg ?? -$x !! $x }
}
sub twice($x) { $x * 2 }

sub by-method($times) {
    my $a = Acc.new;
    for ^$times -> $i { $a.add($i) }
    $a.n
}
sub by-named($times) {
    my $a = Acc.new;
    my $s = 0;
    for ^$times -> $i { $s += $a.pick($i, neg => $i %% 2) }
    $s
}
sub by-sub($times) {
    my $s = 0;
    my $i = 0;
    while $i < $times { $s += twice($i); $i++ }
    $s
}

is by-method(4_999), 4_999 * 4_998 div 2, 'a method call, before the change';
is by-method(6_000), 6_000 * 5_999 div 2, 'a method call, across the change';
is by-named(12_000), 6_000, 'a named argument, across the change';
is by-sub(12_000), 12_000 * 11_999, 'a sub call in a while loop';

# Many short runs of one loop add up to the change.
my $sum = 0;
$sum += by-method(100) for ^120;
is $sum, 120 * 4_950, 'short runs that together pass the change';

my @seen;
for ^6_000 -> $i {
    last if $i == 5_500;
    next if $i %% 1_000;
    @seen.push(twice($i)) if $i > 4_998 && $i < 5_004;
}
is @seen, (9998, 10002, 10004, 10006), 'next and last around the change';

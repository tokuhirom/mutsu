use Test;

# A `for` over a short list runs its loop kernel once the loop has been entered
# often enough. Every answer is checked at each of 40 entries, so before and
# after the kernel is compiled.

plan 5;

sub sum(@r) { my $s = 0; for @r { $s += $_ }; $s }
sub sumv(@r) { my $s = 0; for @r -> $x { $s += $x }; $s }
sub cnt(@w) { my %c; for @w -> $w { %c{$w}++ }; %c.sort.map({ .key ~ .value }).join(',') }
sub mx(@r) { my $m = -Inf; for @r { $m = $_ if $_ > $m }; $m }
sub lst(@r) { my $s = 0; for @r { last if $_ == 3; next if $_ == 2; $s += $_ }; $s }
sub big(@r) { my $p = 1; for @r { $p *= $_ }; $p }
sub nest(@r) { my $s = 0; for @r -> $a { for @r -> $b { $s += $a * $b } }; $s }
sub nu(@r) { my $s = 0e0; for @r { $s += $_ * 0.5e0 }; $s }
sub mut(@r) { for @r { $_++ }; @r.join(',') }
sub st(@r) { my $s = ''; for @r { $s ~= $_ }; $s }

sub always(&code, $expected, $desc) {
    is (^40).map({ code() }).unique.join('|'), $expected, $desc;
}

always { (sum([1, 2, 3]), sum([]), sum([5]), sumv([4, 1]), nest([1, 2, 3])).join(' ') },
    '6 0 5 5 36', 'Int elements';
always { (sum([1, 2.5]), sum([1, 2 ** 70]), sum(['4', 5]), nu([1, 2]), mx([3, 9, 2]), mx([])).join(' ') },
    '3.5 1180591620717411303425 9 1.5 9 -Inf', 'elements of other types, and mixed ones';
always { (big([2 ** 62, 4]), big([2 ** 40, 2 ** 40, 3])).join(' ') },
    '18446744073709551616 3626777458843887524118528', 'an overflow in the loop';
always { (lst([1, 2, 3, 4]), lst([4, 1]), cnt(<a b a>), cnt([]), st(<x y>), st([1, 'z'])).join(' ') },
    '1 5 a2,b1  xy 1z', '`next`, `last`, and Str elements';

my @m = 1, 2;
mut(@m) for ^40;
is @m.join(' '), '41 42', 'a loop that writes the elements';

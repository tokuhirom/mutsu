use Test;

# An `is copy` parameter shadows a same-named outer variable that a closure
# captured: writing the parameter never reaches the outer variable.

plan 11;

my $n = 0;
sub h { $n }

sub assign($n is copy) { $n = 7; $n }
sub postinc($n is copy) { $n++; $n }
sub addto($n is copy) { $n += 5; $n }
sub divto($n is copy) { $n div= 2; $n }
sub catto($n is copy) { $n ~= "x"; $n }
sub typed(Int $n is copy) { $n = 9; $n }
sub methodop($n is copy) { $n .= succ; $n }

is assign(1), 7, 'assignment to the copy';
is postinc(1), 2, '++ on the copy';
is addto(1), 6, '+= on the copy';
is divto(9), 4, 'div= on the copy';
is catto("a"), "ax", '~= on the copy';
is typed(1), 9, 'typed copy';
is methodop(1), 2, '.= on the copy';
is $n, 0, 'the captured outer variable is untouched';
is h(), 0, 'the closure sees the untouched outer variable';

sub g { postinc(10); assign(3); $n }
is g(), 0, 'called from another closure over the outer variable';

# List::Utils' permute: an odometer routine called from a gather loop.
sub n-to-pat($n is copy, $length) {
    my @odometer;
    for 1 .. $length -> $i {
        unshift @odometer, $n % $i;
        $n div= $i;
    }
    $n ?? () !! @odometer;
}
my $count = 0;
my @perms = gather loop {
    my @pattern = n-to-pat($count++, 3);
    last unless @pattern;
    take @pattern.item;
};
is @perms.elems, 6, 'the gather loop counter advances';

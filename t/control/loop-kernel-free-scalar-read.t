use Test;

# A loop kernel reads an enclosing routine's scalar from a word of its cell
# instead of calling a helper on every iteration (#17971). The word must be
# the value the variable has now, whoever stored it.

plan 14;

sub scan-to(Int $n) {
    my int $len = $n;
    my sub scan(Int $from) {
        my int $p = $from;
        $p++ while $p < $len;
        $p
    }
    my @r = scan(0), scan(7);
    $len = $n + 5;
    @r.push: scan(0);
    @r.join(' ')
}
is scan-to(1000), '1000 1000 1005', 'a nested sub reads the enclosing variable';
is scan-to(3000), '3000 3000 3005', 'and the one of the next call';

sub closure-to(Int $n) {
    my $len = $n;
    my &c = { my $p = 0; $p++ while $p < $len; $p };
    my $a = c();
    $len += 10;
    "$a {c()}"
}
is closure-to(500), '500 510', 'a closure reads its captured variable';

sub param-to(Int $n) {
    my sub scan() { my int $p = 0; $p++ while $p < $n; $p }
    scan()
}
is param-to(700), 700, 'a read-only parameter';

sub negative(Int $n) {
    my int $low = -$n;
    my sub scan() { my int $p = 0; $p-- while $p > $low; $p }
    scan()
}
is negative(600), -600, 'a negative value';

{
    my $limit = 2 ** 60;
    my sub count() { my $c = 0; for ^500 { $c++ if $_ < $limit }; $c }
    is count(), 500, 'a value too big for the inline word';
    $limit = 2 ** 70;
    is count(), 500, 'a big Int';
    $limit = 99.5;
    is count(), 100, 'a Rat';
    $limit = 10;
    is count(), 10, 'and a small Int again';
}

{
    my ($a, $b, $c, $d, $e, $f, $g, $h, $i, $j) = 1..10;
    my sub sum() { my $s = 0; for ^300 { $s = $s + $a + $b + $c + $d + $e + $f + $g + $h + $i + $j }; $s }
    is sum(), 300 * 55, 'more variables than the table has words';
    $j = 0;
    is sum(), 300 * 45, 'the last of them changes';
}

{
    my $n = 0;
    my sub bump() { my $s = 0; for ^400 { $n = $n + 1; $s = $s + $n }; $s }
    is bump(), 80200, 'a variable the loop itself writes';
}

{
    my $go = 0;
    my $seen = start { my int $spins = 0; $spins++ while $go < 1; $go };
    sleep 0.05;
    $go = 1;
    is await($seen), 1, 'a store by another thread ends the loop';
    is scan-to(1000), '1000 1000 1005', 'the first loop is right after a thread';
}

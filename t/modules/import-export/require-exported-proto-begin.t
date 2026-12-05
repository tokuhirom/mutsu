say '1..1';

BEGIN { require Test; }
my proto sub subtest(Mu, |) {*}
my multi sub subtest($number, +values) { "mine $number" }
say subtest(2, 3) eq 'mine 2'
    ?? 'ok 1 - BEGIN require does not import an exported proto'
    !! 'not ok 1 - BEGIN require does not import an exported proto';

say '1..1';

{ require Test; }
my proto sub skip(Mu, |) {*}
my multi sub skip($number, +values) { "mine $number" }
say skip(1, 2) eq 'mine 1'
    ?? 'ok 1 - require does not import an exported proto'
    !! 'not ok 1 - require does not import an exported proto';

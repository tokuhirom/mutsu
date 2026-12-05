use lib 't/lib';

say '1..2';

{ require Test; }
my proto sub skip(Mu, |) {*}
my multi sub skip($number, +values) { "mine $number" }
say skip(1, 2) eq 'mine 1'
    ?? 'ok 1 - require does not import an exported proto'
    !! 'not ok 1 - require does not import an exported proto';

{ require BodiedProtoUnitFile; }
my proto sub bodied-proto-sel(Mu, |) {*}
my multi sub bodied-proto-sel($number, +values) { "mine $number" }
say bodied-proto-sel(2, 3) eq 'mine 2'
    ?? 'ok 2 - a renamed unit module does not leak its proto'
    !! 'not ok 2 - a renamed unit module does not leak its proto';

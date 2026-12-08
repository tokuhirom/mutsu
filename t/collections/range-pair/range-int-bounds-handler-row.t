use Test;

plan 9;

my $method = 'int-bounds';
my ($from, $to);
ok (3^..^8)."$method"($from, $to), 'dynamic method name reaches the rw candidate';
is "$from/$to", '4/7', 'the candidate writes both caller lexicals';

my $alias := $from;
ok (10..12).int-bounds($alias, $to), 'an alias can supply an rw argument';
is "$from/$to", '10/12', 'the alias keeps the caller cell identity';

my ($missing_from, $missing_to);
nok (1.5..8).int-bounds($missing_from, $missing_to), 'fractional lower bound has no integer bounds';
ok !$missing_from.defined && !$missing_to.defined, 'a declined candidate leaves rw arguments untouched';

is-deeply (3^..^8).int-bounds, (4, 7), 'the pure zero-argument candidate remains distinct';

class CustomRange is Range {
    method int-bounds($a is rw, $b is rw) {
        $a = 41;
        $b = 42;
        True
    }
}
my ($custom_from, $custom_to);
ok CustomRange.new(1, 2).int-bounds($custom_from, $custom_to), 'a subclass override wins';
is "$custom_from/$custom_to", '41/42', 'the subclass receives both rw arguments';

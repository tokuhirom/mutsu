use Test;

# `temp` / `let` over an accessor whose quoted name interpolates (#23521).

plan 17;

class Counter {
    has $.n is rw = 1;
    method run($m) {
        { temp self."$m"() = 7; is $!n, 7, 'temp self."$m"() = v' }
        is $!n, 1, 'restored on self';
    }
}

my $o = Counter.new;
my $m = 'n';

{ temp $o."$m"() = 5; is $o.n, 5, 'temp $o."$m"() = v' }
is $o.n, 1, 'restored';

{ temp $o."$m"(); $o.n = 6; is $o.n, 6, 'a bare temp' }
is $o.n, 1, 'restored after a bare temp';

{ temp $o."$m"() += 7; is $o.n, 8, 'temp with a compound assignment' }
is $o.n, 1, 'restored after a compound assignment';

my $calls = 0;
{ temp $o."{ $calls++; 'n' }"() = 3; is $o.n, 3, 'a name from a block' }
is $o.n, 1, 'restored after a name from a block';
is $calls, 1, 'the name is computed once';

my @o = $o;
{ temp @o[0]."$m"() = 4; is $o.n, 4, 'over an element' }
is $o.n, 1, 'restored over an element';

$o.run('n');

{ let $o."$m"() = 9; True }
is $o.n, 9, 'a let that succeeds stays';
try { let $o."$m"() = 2; die }
is $o.n, 9, 'a let that fails is restored';

$o."$m"() += 1;
is $o.n, 10, 'a compound assignment through a quoted name';
$calls = 0;
$o."{ $calls++; 'n' }"() ~= 'x';
is "$o.n() $calls", '10x 1', 'which computes the name once';

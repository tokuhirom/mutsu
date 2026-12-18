use Test;
use NativeCall;

# A CArray element bound with `:=` is a Proxy. Passing it to a typed
# parameter must FETCH it on every call, not only on the first one
# (CSS::Properties' box edges, #22681).

plan 3;

sub f(UInt:D $x) { $x + 1 }

my $a = CArray[uint16].new(3, 4);
my @got;
my $n = 0;
for <a b> {
    my $edge := $a[$n++];
    @got.push: f($edge);
}
is-deeply @got, [4, 5], 'element refs pass a UInt:D check on every call';

sub g(Int $x) { $x * 2 }
my $r := $a[1];
is g($r), 8, 'first call';
is g($r), 8, 'second call through the cached path';

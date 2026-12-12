use Test;

# A sigilless name binds what it is given, so a Proxy is not FETCHed when it
# is bound: a FETCH/STORE method's raw `\SELF:` invocant is the Proxy object
# itself, and calling methods on it does not recurse through FETCH (#21467,
# Scalar::History).

plan 9;

class P is Proxy {
    has $!v = 0;
    method new(:&FETCH!, :&STORE!) is raw { self.Proxy::new(:&FETCH, :&STORE) }
    method cur(\SELF:) { $!v }
    method put(\SELF: $x) { $!v = $x }
}
my $p := P.new(
    FETCH => method (\SELF:) { SELF.cur },
    STORE => method (\SELF: $x) { SELF.put($x) },
);
$p = 5;
is $p, 5, 'FETCH and STORE call the Proxy subclass\'s own methods on their \SELF invocant';
$p = 7;
is $p + 1, 8, 'a later store and fetch go through them again';
is $p.VAR.^name, 'P', '.VAR is the Proxy subclass object';
is $p.VAR.cur, 7, 'a method on .VAR reads the object, not the fetched value';

my $q := Proxy.new(FETCH => method (\SELF:) { 42 }, STORE => method (\SELF: $x) { });
is $q, 42, 'binding the \SELF invocant does not FETCH it';

my $n := Proxy.new(FETCH => method (\SELF:) { SELF.^name }, STORE => method (\SELF: $x) { });
is $n, 'Proxy', '.^name of the \SELF invocant is the Proxy\'s, without a FETCH';

my $store-saw;
my $s := Proxy.new(FETCH => method (\SELF:) { 1 }, STORE => method (\SELF: $x) { $store-saw = SELF.^name });
$s = 3;
is $store-saw, 'Proxy', 'STORE\'s \SELF invocant is the Proxy object too';

my @fetches;
my $r := Proxy.new(FETCH => method () { @fetches.push(1); 1 }, STORE => method ($x) { });
my \x = $r;
is @fetches.elems, 0, 'my \x = $proxy does not FETCH at the declaration';
is x, 1, 'a read of the sigilless name does';

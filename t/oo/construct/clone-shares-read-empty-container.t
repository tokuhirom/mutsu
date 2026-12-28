use Test;

# Rakudo makes the container of an `@` or `%` attribute on its first use, also
# when that use only reads it, and `clone` shares a container that exists
# (#24051).

plan 21;

sub shared($x) {
    my $y = $x.clone;
    $y.a.push(1);
    $x.a.elems == 1
}
sub shared-hash($x) {
    my $y = $x.clone;
    $y.a<z> = 1;
    $x.a.elems == 1
}

class A { has @.a; has $.n = 1 }
nok shared(A.new), 'an untouched array is not shared';
{ my $x = A.new; $x.n; nok shared($x), 'nor after a read of another attribute' }
{ my $x = A.new; $x.a; ok shared($x), 'an array read by its accessor is' }
{ my $x = A.new; $x.a.elems; ok shared($x), 'also when a method was called on it' }
{ my $x = A.new; $x.a.push(5); $x.a.pop; ok shared($x), 'an array filled and emptied by pop' }

for 1..20 -> $i {
    my $x = A.new;
    $x.a;
    unless shared($x) { flunk "read number $i"; last }
    LAST pass 'every read in a loop counts';
}

class RW { has @.a is rw }
{ my $x = RW.new; $x.a; ok shared($x), 'an `is rw` accessor' }

class Typed { has Int @.a }
{ my $x = Typed.new; $x.a; ok shared($x), 'a typed array' }

class Inner {
    has @.a;
    method emptied-by-shift { @!a.push(1); @!a.shift }
    method emptied-by-splice { @!a.push(1); @!a.splice }
}
{ my $x = Inner.new; $x.emptied-by-shift; ok shared($x), 'emptied by shift in a method' }
{ my $x = Inner.new; $x.emptied-by-splice; ok shared($x), 'emptied by splice in a method' }

class Built { has @.a; submethod BUILD(:@!a) { } }
ok shared(Built.new), 'an attributive parameter that was given nothing';

class H { has %.a }
{ my $x = H.new; $x.a; ok shared-hash($x), 'a hash read by its accessor' }

class BuiltHash { has %.a; submethod BUILD(:%!a) { } }
ok shared-hash(BuiltHash.new), 'a hash parameter that was given nothing';

class PrivateArray {
    has @.a;
    method count { @!a.elems }
    method maybe($read) { @!a.elems if $read }
}
class PrivateHash {
    has %.a;
    method count { %!a.elems }
}
{ my $x = PrivateArray.new; $x.count; ok shared($x), 'a private array read' }
{ my $x = PrivateHash.new; $x.count; ok shared-hash($x), 'a private hash read' }
{ my $x = PrivateArray.new; $x.maybe(False); nok shared($x), 'an untaken branch' }
{ my $x = PrivateArray.new; $x.maybe(True); ok shared($x), 'a taken branch' }
ok shared(PrivateArray.new.clone), 'the clone itself has initialized slots';
class NativeArray {
    has int @.a;
    method count { @!a.elems }
}
nok shared(NativeArray.new), 'native element metadata leaves the slot untouched';
{ my $x = NativeArray.new; $x.count; ok shared($x), 'a private native array read' }
ok (1..100).map({
    my $x = PrivateArray.new;
    $x.count;
    shared($x)
}).all, 'repeated calls still record a private read';

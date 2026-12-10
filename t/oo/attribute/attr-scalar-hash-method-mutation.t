use Test;

# A mutating container method on a `$` attribute that holds a Hash or an
# Array reaches the instance, however the attribute was set: its default,
# BUILD, or another method (#20948; Context).

plan 6;

class E {
    has $!kw = {};
    method go { $!kw.push((b => 1)); $!kw.elems }
    method n { $!kw.elems }
}
my $e = E.new;
is $e.go, 1, 'push on a defaulted scalar hash attribute';
is $e.n, 1, 'another method sees the pushed pair';

class B {
    has $!kv;
    has $!a;
    submethod BUILD() { $!kv = Hash[Mu,Any].new; $!a = [] }
    method set($k, $v) { $!kv.append(:{($k) => $v}) }
    method has($k) { $!kv{$k}:exists }
    method add($x) { $!a.append($x) }
    method count { $!a.elems }
}
my $b = B.new;
$b.set('a', 'b');
ok $b.has('a'), 'append of an object-hash pair on a BUILD-set attribute';
my $obj = B.new;
$b.set($obj, 1);
ok $b.has($obj), 'an object key is kept';
$b.add(5); $b.add(6);
is $b.count, 2, 'append on a scalar attribute holding an Array';

class L {
    has $!kw = {};
    method go { $!kw.push((b => 1)); my $l = Lock.new; $l.protect({ $!kw.push((c => 1)) }); $!kw.elems }
}
is L.new.go, 2, 'a push inside a closure in the method also reaches the attribute';

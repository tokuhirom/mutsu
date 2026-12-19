use Test;

# Compiled bodies of the specializing tier (ADR-22739 S3) with the guards past
# S2: typed read-only parameters returned bare, the rw-argument marker of a
# method call, a class name, `.defined`, a call of a code value, list
# arguments, and a call site that sees more than one argument tuple. Each
# method runs past the settle point; the results must be those of its frame.

plan 11;

my constant N = 1500;

class Node {
    has Mu $.value;
    has Node $.next;
}

class Chain {
    has Callable $.cmp = -> Mu $a, Mu $b { $a.tail <=> $b.tail };
    has Callable $!test;
    has Int $.seen = 0;

    method !ensure(--> Nil) {
        return if $!test.defined;
        my &c = $!cmp;
        $!test = -> Mu $x, Mu $y --> Bool:D { &c($x, $y) === Less };
        Nil
    }
    method !less(Mu $a, Mu $b --> Bool:D) {
        self!ensure;
        $!test($a, $b)
    }
    # Typed read-only parameters returned bare, recursion that passes a type
    # object where it passed an instance, list arguments through a call.
    method pick(Node $a, Node $b --> Node) {
        return $b unless $a;
        return $a unless $b;
        $!seen = $!seen + 1;
        self!less($b.value, $a.value) ?? $b !! self.pick($a.next, $b)
    }
    method kind() { Node }
}

my $c = Chain.new;
my $x = Node.new(value => ('x', 5), next => Node.new(value => ('y', 1)));
my $y = Node.new(value => ('z', 3));
my @got;
for ^N { @got.push: $c.pick($x, $y).value.head }
is @got.unique.join(','), 'z', 'a recursive body with a closure comparator';
is $c.seen, N, 'its attribute stores';
is $c.kind.^name, 'Node', 'a class name is the type object';
for ^N { $c.kind }
ok $c.kind === Node, 'the compiled body answers the type object';

# A closure that dies, past the settle point.
my $boom = Chain.new(cmp => -> $a, $b { die "cmp-died" if $a.tail == 99; $a.tail <=> $b.tail });
for ^N { $boom.pick($x, $y) }
my $z = Node.new(value => ('w', 99));
throws-like { $boom.pick($x, $z) }, X::AdHoc, message => 'cmp-died', 'a dying closure call';

# A method that binds a positional to its caller's container switches the
# rw-argument marker's guard off: the call writes through.
class Sink {
    method take($y is rw) { $y = 9 }
}
class Holder {
    has $.v is rw = 1;
    method put(Sink $s) { $s.take($!v); $!v }
}
my $h = Holder.new;
my $s = Sink.new;
my @v;
for ^N { $h.v = 1; @v.push: $h.put($s) }
is @v.unique.join(','), '9', 'an rw parameter still writes the caller container';

# `.defined` on a code attribute before and after it is set.
class Lazy {
    has Callable $!f;
    has Int $.made = 0;
    method get() {
        return 1 if $!f.defined;
        $!made = $!made + 1;
        $!f = -> { 1 };
        0
    }
    method reset() { $!f = Callable }
}
my $l = Lazy.new;
my $sum = 0;
for ^N { $sum += $l.get; $l.reset if $_ %% 2 }
is $l.made, N div 2 + 1, '.defined of a code attribute';
is $sum, N div 2 - 1, 'and of its type object';

# A list argument keeps its list through a compiled call.
class Pairs {
    method tail-of(Mu $p) { $p.tail }
    method via(Mu $p) { self.tail-of($p) + 0 }
}
my $p = Pairs.new;
my $t = 0;
for ^N { $t += $p.via(('a', $_)) }
is $t, (^N).sum, 'list arguments';

# A call of a code value with plain arguments, and one that dies.
class Ap {
    has $.f = -> $a, $b { die "ap-died" if $a == -1; $a * 10 + $b };
    has $.n = 0;
    method run($a, $b) { $!n = $!n + 1; $!f($a, $b) + 1 }
}
my $ap = Ap.new;
my $r = 0;
for ^N { $r += $ap.run($_, 2) }
is $r, (^N).map({ $_ * 10 + 3 }).sum, 'a closure call with plain arguments';
throws-like { $ap.run(-1, 0) }, X::AdHoc, message => 'ap-died', 'a dying closure call after a store';

use Test;

# `for` loops over arrays, `.kv` and Int ranges in method bodies that the
# specializing tier compiles after enough calls (ADR-22739, ADR-22989): the
# loop runs in the compiled body, or a frame continues it mid-iteration.

plan 31;

class L {
    has @.n;
    has @.log;
    method one($x) { $x }
    method note-it($x) { @!log.push($x) }
    method add($x) { @!n.push($x) }
    method put($i, $x) { @!n[$i] = $x }
    method drop() { @!n.shift }
    method replace(*@x) { @!n = @x }

    method sum() { my $s = 0; for @!n -> $a { $s = $s + self.one($a) }; $s }
    method sum-of(@z) { my $s = 0; for @z -> $a { $s = $s + self.one($a) }; $s }
    method kv-sum() { my $s = 0; for @!n.kv -> $i, $a { $s = $s + $i * self.one($a) }; $s }
    method kv-of(@z) { my $s = 0; for @z.kv -> $i, $a { $s = $s + $i * self.one($a) }; $s }
    method span($a, $b) { my $s = 0; for $a .. $b -> $i { $s = $s + self.one($i) }; $s }
    method span-ex($a, $b) { my $s = 0; for $a ..^ $b -> $i { $s = $s + self.one($i) }; $s }
    method rows(@z) { my $s = 0; for @z -> @r { $s = $s + self.one(@r).elems }; $s }
    method kv-rows(@z) { my $s = 0; for @z.kv -> $i, @r { $s = $s + $i + self.one(@r).elems }; $s }
    method items(@z) { my $s = 0; for @z -> $r { $s = $s + self.count($r) }; $s }
    method count($x) { my @c = $x; @c.elems }

    method grow() { my $s = 0; for @!n -> $a { self.add($a + 10) if $a < 3; $s = $s + $a }; $s }
    method later() { my $s = 0; for @!n -> $a { self.put(2, 50); $s = $s + $a }; $s }
    method current() { my $s = 0; for @!n -> $a { self.put(0, 50); $s = $s + $a }; $s }
    method kv-later() { my $s = 0; for @!n.kv -> $i, $a { self.put(2, 50); $s = $s + $a }; $s }
    method shifting() { my $s = 0; for @!n -> $a { self.drop if $a == 1; $s = $s + $a }; $s }
    method whole() { my $s = 0; for @!n -> $a { self.replace(7, 8) if $a == 1; $s = $s + $a }; $s }
    method skips() { my $s = 0; for @!n -> $a { next if $a == 2; $s = $s + self.one($a) }; $s }
    method stops() { my $s = 0; for @!n -> $a { last if $a == 3; $s = $s + self.one($a) }; $s }
    method returns() { for @!n -> $a { return self.one($a) if $a > 1 }; 0 }
    method kv-ends(@z) { my $s = 0; for @z.kv -> $i, $a { $s = $s + self.one($a) }; self.one($s) + 1 }

    # The regex is the frame's: it takes over inside the iteration.
    method frame-after-store() {
        my $s = '';
        for @!n -> $a {
            self.put(0, 50);
            self.add(4) if $a == 1;
            $s = $s ~ (self.one($a) == 1 ?? "a$a".subst(/a/, 'b') !! $a);
        }
        $s
    }
    method frame-kv() {
        my $s = '';
        for @!n.kv -> $i, $a {
            self.put($i, 50);
            $s = $s ~ (self.one($i) == 1 ?? "a$a".subst(/a/, 'b') !! $a);
        }
        $s
    }
    method frame-whole() {
        my $s = '';
        for @!n -> $a {
            self.replace(7, 8, 9, 10) if $a == 1;
            $s = $s ~ (self.one($a) == 1 ?? "a$a".subst(/a/, 'b') !! $a);
        }
        $s
    }
    method assigns() { my $s = 0; for @!n -> $a { $a = 5; $s = $s + self.one($a) }; $s }
    method kv-assigns() { my $s = 0; for @!n.kv -> $i, $a { $a = 5; $s = $s + self.one($a) }; $s }
}

# The result of `f` on a fresh object, the same for each of 400 calls.
sub always(&f) {
    my %seen;
    %seen{ f(L.new(n => [1, 2, 3])).raku }++ for ^400;
    %seen.keys.sort.join(' / ')
}

is always(*.sum), '6', 'an attribute array';
is always(*.sum-of([4, 5])), '9', 'an Array argument';
is always(*.sum-of((4, 5, 6))), '15', 'a List argument';
is always(*.sum-of([])), '0', 'an empty one';
is always(*.kv-sum), '8', '`.kv` of an attribute';
is always(*.kv-of((4, 5, 6))), '17', '`.kv` of a List';
is always(*.kv-of([])), '0', '`.kv` of an empty Array';
is always({ .span(1, 4) + .span(3, 3) * 100 + .span(2, 1) * 1000 }), '310', '`$a .. $b`';
is always({ .span-ex(-1, 4) + .span-ex(3, 3) * 100 }), '5', '`$a ..^ $b`';
is always(*.span(1.5, 4)), '7.5', 'a Rat range';
is always(*.rows([[1, 2], [3, 4, 5]])), '5', 'an `@` parameter';
is always(*.kv-rows([[1, 2], [3, 4, 5]])), '6', '`.kv -> $i, @r`';
is always(*.items([[1, 2], [3], { :a, :b }, 4])), '4', 'a `$` parameter itemizes what it holds';
is always(*.sum-of([1, 2.5, 3e0])), '6.5e0', 'mixed elements';
is always(*.grow), '29', 'elements pushed by the body are looped over';
is always(*.later), '53', 'a store to a later element is seen';
is always(*.current), '6', 'a store to the current one is not';
is always(*.kv-later), '53', '`.kv`: a store to a later element is seen';
is always(*.shifting), '4', 'an element shifted off';
is always(*.whole), '6', 'a wholesale assignment leaves the loop its elements';
is always(*.skips), '4', '`next`';
is always(*.stops), '3', '`last`';
is always(*.returns), '2', '`return`';
is always(*.kv-ends([1, 2, 3])), '7', 'code after a `.kv` loop';
is always(*.frame-after-store), '"b1234"', 'a frame continues the iteration with the item it had';
is always(*.frame-kv), '"1b23"', '... of a `.kv` loop';
is always(*.frame-whole), '"b123"', '... and over the elements the loop started with';
is always({ (try .assigns) // 'died' }), '"died"', 'the parameter is readonly';
is always({ (try .kv-assigns) // 'died' }), '"died"', '... both of a `.kv` loop';
is always({ my $o = $_; my @r = gather { for $o.n -> $a { take $o.one($a) } }; +@r }), '3', 'a gather around it';
{
    my Int @t = 1, 2, 3;
    is always(*.sum-of(@t)), '6', 'a typed Array';
}

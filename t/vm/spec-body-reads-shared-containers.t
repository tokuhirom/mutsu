use Test;

# Routines called often run specialized bodies. Such a body reads an array or
# a hash that other threads restructure under the container's lock, as the
# ordinary path does. Unsynchronized concurrent mutation has no defined answer
# in Raku, so this pins mutsu's guarantee, not a Raku one: every round
# finishes, with no panic and no corrupted heap.

plan 17;

sub has-key(%h, $k)  { my $x = $k; %h{$x}:exists }
sub count-keys(%h)   { my $n = 0; for %h.keys -> $k { $n++ }; $n }
sub hash-elems(%h)   { my $n = %h.elems; $n + 0 }
sub array-elems(@a)  { my $n = @a.elems; $n + 0 }
sub array-true(@a)   { my $n = 0; $n++ if @a; $n }
sub list-pairs($a)    { my $n = 0; for $a.list.kv -> $i, $x { $n++ }; $n }
sub reversed(@a)     { my $n = 0; for @a.reverse -> $x { $n++ }; $n }
sub refilled(@a)     { my @b = 1; @b = @a; my $c = $[ @a ]; @b.elems }
sub mapped(@a)       { my @b = @a.map({ $_ + 1 }); @b.elems }
my &taken = -> $a    { my $n = (* + *)(|$a[0..1]); $a[1], $n };

sub picked(@a, %h)   { my $n = @a ?? 1 !! 2; %h ?? $n !! 3 }
sub cut(@a)          { my $n = 'a1b'.split(@a, :skip-empty).elems; $n + 0 }

sub all-of(@a)       { ([&&] @a.map(* >= 0)) ?? 1 !! 2 }
sub all-true(@a)     { ([&&] @a) ?? 1 !! 2 }
sub names(@a)        { my $s = @a>>.WHICH.join('|'); $s.chars }
sub slipped(@a)      { my @r = |@a; @r.elems }
sub same(@a)         { @a }
sub typed(@a) { (@a.all ~~ Cool, @a ~~ (Hash | Positional:D)) }
sub looped(@a)       { my $n = 0; for same(@a) -> $x { $n++ }; $n }

# Stores and reads through the containers of an attribute.
class Held {
    has @.a is rw;
    has %.h is rw;
    method store($k) { my $n = 0; if @!a.elems > 1 { @!a[0][0] = $k; $n++ }; %!h<row><x> = $k; $n }
    method pair($k)  { %!h{$k}:p }
}

my %warm = a => 1;
my @warm = 1, 2, 3;
sub two-first(@a)    { my ($x, $y) = @a; $y }
sub sliced(@a)       { my @b = @a[0, 1]; my $n = @a[1 .. *].elems; @b.elems }
my $held = Held.new(a => ([1, 2], [3, 4]), h => { row => { x => 1 } });
my @seen;
for ^400 {
    @seen = has-key(%warm, 'a'), count-keys(%warm), hash-elems(%warm),
        array-elems(@warm), array-true(@warm), mapped(@warm),
        list-pairs(@warm), reversed(@warm), refilled(@warm), taken((3, 4)),
        two-first(@warm), sliced(@warm), picked(@warm, %warm),
        cut(<1 2>), all-of(@warm), all-true(@warm), names(@warm),
        slipped(@warm), looped(@warm), $held.store(5), $held.pair('row').key, typed(@warm);
}
is @seen[0], True, ':exists';
is @seen[1], 1, 'for over .keys';
is @seen[2], 1, '.elems of a hash';
is @seen[3], 3, '.elems of an array';
is @seen[4], 1, 'an array as a condition';
is @seen[5], 3, '.map into an array';
is @seen[6], 3, 'for over .list.kv';
is @seen[7], 3, 'for over .reverse';
is @seen[8], 3, 'an array refilled from it';
is @seen[9], (4, 7), 'elements handed on, and slipped into a call';
is @seen[10], 2, 'an array into two variables';
is @seen[11], 2, 'a slice of an array';
is @seen[12], 1, 'an array and a hash as conditions of ?? !!';
is @seen[13], 2, 'an array of separators';
is @seen[14 .. 18], (1, 1, 17, 3, 3),
    'the conjunction of a mapped array and of an array, >>.WHICH, a slip, a loop over a call';
is @seen[*-1], (True, True), 'type tests of an array and of its elements';

for ^20 {
    my %h = (^40).map({ "k$_" => 1 });
    my @a = ^20;
    await (^6).map: -> $i {
        start {
            for ^300 -> $k {
                if $i == 0    { %h{"n$k"} = 1; $held.h{"n$k"} = 1 }
                elsif $i == 1 { %h{"n$k"}:delete; @a.push($k); @a.pop; $held.h{"n$k"}:delete }
                elsif $i == 2 { @a.unshift($k); @a.shift; $held.a.push([0, 0]); $held.a.pop }
                elsif $i == 3 { @a.append(1, 2); @a.splice(0, 2) }
                else {
                    has-key(%h, "n$k"); count-keys(%h); hash-elems(%h);
                    array-elems(@a); array-true(@a); mapped(@a);
                    list-pairs(@a); reversed(@a); refilled(@a); taken(@a);
                    two-first(@a); sliced(@a); picked(@a, %h); cut(@a);
                    all-of(@a); all-true(@a); names(@a); slipped(@a);
                    looped(@a); typed(@a); $held.store($k); $held.pair("n$k");
                }
            }
        }
    }
}
pass 'readers and writers on six threads finish';

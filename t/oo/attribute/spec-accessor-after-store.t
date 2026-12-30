use Test;

# An attribute written and then read through an accessor in the same method
# answers the new value once the method runs compiled.

plan 44;

role Named {
    has $.tag is rw = 0;
    method role-acc($v) { $!tag = $v; self.tag }
}
class P { has $.p = 0; method both($v) { $!p = $v; self.p } }
class C is P does Named {
    has $.x = 1;
    has Int $.i = 1;
    has $.y = 1;
    has $.rw is rw = 1;
    has $.priv-user = 0;
    has $.obj;
    has @.a;
    has @.all;
    has &.f;
    has $.other;

    method set($v)       { $!x = $v; self.x }
    method dot($v)       { $!x = $v; $.x }
    method ret($v)       { $!x = $v; return self.x }
    method via($o, $v)   { $!x = $v; $o.x }
    method typed(Int $v) { $!i = $v; self.i }
    method two($v)       { $!x = $v; $!y = self.x; $!y }
    method pair($v)      { $!x = $v; $!y = $v + 1; self.y - self.x + $v - 1 }
    method twice($v)     { $!x = 0; $!x = $v; self.x }
    method cond($v)      { $!x = $v; self.x == $v ?? self.x !! -5 }
    method str($v)       { $!x = $v; "{self.x}".Int }
    method interp($v)    { $!x = $v; "$.x".Int }
    method mine($v)      { $!x = $v; my $k = self.x; $k }
    method step($v)      { $!x = $v; $!x++; self.x - 1 }
    method sum($v)       { $!x = $v; self.x + self.x - $v }
    method rw-acc($v)    { $!rw = $v; self.rw }
    method rw-sum($v)    { $!rw = $v; self.rw + self.rw - $v }
    method agg($v)       { $!x = $v; @!a = $v, 1; self.a[0] + self.x - $v }
    method keep($v)      { $!x = $v; my $old = $!y; $!y = $v; self.x + self.y - $v }
    method if-set($v)    { if $v %% 2 { $!x = $v } else { $!x = $v }; self.x }
    method loop-set($v)  { for ^3 { $!x = $v + $_ }; self.x - 2 }
    method obj-set($o)   { $!obj = $o; self.obj }
    method nil-set($v)   { $!x = $v; $!x = Nil; self.x.defined ?? 1 !! $v }
    method get-x()       { $!x }
    method hyper($v)     { $!x = $v; @!all>>.get-x[0] }
    method hyper-acc($v) { $!x = $v; @!all>>.x[0] }
    method mapped($v)    { $!x = $v; my @r = @!all.map(-> $o { $o.x }); @r[0] }
    method summed($v)    { $!x = $v; @!all.map({ .x }).sum }
    method star($v)      { $!x = $v; @!all.map(*.x).sum }
    method code($v)      { $!x = $v; &!f() }
    method param-code(&c, $v) { $!x = $v; c() }
    method through($v)   { $!x = $v; $!other.back-x }
    method run-set($v)   { self.set($v) }
    method run-dot($v)   { self.dot($v) }
    method run-two($v)   { self.two($v) }
    method run-typed($v) { self.typed($v) }
    method run-mine($v)  { my $r = self.mine($v); $r }
    method run-sum($v)   { self.set($v) + self.set($v) - $v }
    method run-far($v)   { self.run-set($v) }
    method run-via($v)   { self.via(self, $v) }
    method run-loop($v)  { my $r; for ^2 { $r = self.set($v) }; $r }
    method set-other($o) { $!other = $o }
}
class Back { has $.c; method back-x() { $!c.x } }

my $c = C.new;
$c.all.push($c);
$c = C.new(:f({ $c.x }), :all($c.all));
$c.all[0] = $c;
$c.set-other(Back.new(:$c));

my &block = { $c.x };

sub bad(&call) { my $n = 0; for 1..400 -> $v { $n++ unless call($v) == $v }; $n }

for <set dot ret typed two pair twice cond str interp mine step sum rw-acc rw-sum
     role-acc agg keep if-set loop-set nil-set hyper hyper-acc mapped summed
     star code through both> -> $m {
    is bad(-> $v { $c."$m"($v) }), 0, $m;
}
is bad(-> $v { $c.set($v) }), 0, 'a call by name';
is bad(-> $v { $c.via($c, $v) }), 0, 'the same object under another name';
is bad(-> $v { $c.param-code(&block, $v) }), 0, 'a block that reads the object';
{
    my $d = C.new(:x(7));
    is (1..400).grep(-> $v { $c.via($d, $v) != 7 }).elems, 0, 'another object keeps its own value';
}
{
    my $n = 0;
    for 1..400 { my $o = P.new; $n++ unless $c.obj-set($o) === $o }
    is $n, 0, 'an object';
}

# A method called from another one is built into its caller's code after more
# calls than those above.
for <run-set run-dot run-two run-typed run-mine run-sum run-far run-via run-loop> -> $m {
    my $n = 0;
    given $m {
        when 'run-set'   { for 1..3000 { $n++ unless $c.run-set($_) == $_ } }
        when 'run-dot'   { for 1..3000 { $n++ unless $c.run-dot($_) == $_ } }
        when 'run-two'   { for 1..3000 { $n++ unless $c.run-two($_) == $_ } }
        when 'run-typed' { for 1..3000 { $n++ unless $c.run-typed($_) == $_ } }
        when 'run-mine'  { for 1..3000 { $n++ unless $c.run-mine($_) == $_ } }
        when 'run-sum'   { for 1..3000 { $n++ unless $c.run-sum($_) == $_ } }
        when 'run-far'   { for 1..3000 { $n++ unless $c.run-far($_) == $_ } }
        when 'run-via'   { for 1..3000 { $n++ unless $c.run-via($_) == $_ } }
        when 'run-loop'  { for 1..3000 { $n++ unless $c.run-loop($_) == $_ } }
    }
    is $n, 0, "$m, 3000 calls";
}
{
    class Holder { has $.c; method run($v) { $!c.set($v) } }
    my $h = Holder.new(:$c);
    my $n = 0;
    for 1..3000 { $n++ unless $h.run($_) == $_ }
    is $n, 0, "a setter of another object, 3000 calls";
}

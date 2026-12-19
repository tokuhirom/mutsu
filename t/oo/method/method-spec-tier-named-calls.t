use Test;

# Compiled bodies of the specializing tier (ADR-22739) that pass named
# arguments, and small methods the slot frame runs being specialized too.
# Each method is called past the settle point (in sink position, where the
# tier is entered); the results must be those of the method's frame, also
# when a frame continues the body part-way (MUTSU_SPEC_STRESS=1).

plan 10;

my constant N = 1500;

class C {
    has $.t = 0;
    method m(Int $a, Bool :$f = False) { $!t = $!t + ($f ?? $a * 10 !! $a); self }
    method lit($x) { self.m($x, :f); self.m($x, :!f); self.m($x); 1 }
    method pair($x, Bool :$flag = True) { self.m($x, f => $flag); self.m($x, :f($flag)); 1 }
    method var($x, Bool :$flag = True) { self.m($x, :$flag); self.m($x, :f($flag)); 1 }
    method own($x, Bool :$f = True) { self.m($x, :$f); 1 }
    method set(:$v! is rw) { $v = 7; self }
    method cap(|c) { $!t = $!t + c<v>; self }
    method rw($x) { my $v = $x; self.set(:$v); $!t = $!t + $v; 1 }
    method keep($x) { my $v = $x; self.cap(:$v); 1 }
    method pick(C $a, C $b --> C) { $a }
    method via($o) { self.pick($o, self).m(1); 1 }
}

my $a = C.new;
$a.lit(2) for ^N;
is $a.t, N * 24, 'literal named arguments';

my $b = C.new;
$b.pair(3) for ^N;
is $b.t, N * 60, 'named arguments from a parameter';

my $c = C.new;
$c.pair(1, :!flag) for ^N;
is $c.t, N * 2, 'a False named argument';

my $d = C.new;
$d.var(1) for ^N;
is $d.t, N * 11, 'a :$var argument (an unknown named goes to %_)';

my $e = C.new;
my $o = C.new;
$e.via($o) for ^N;
is $o.t, N, 'a small typed method returns its argument';
is $e.t, 0, 'the receiver is untouched';

my $f = C.new;
$f.own(2) for ^N;
$f.own(1, :!f) for ^N;
is $f.t, N * 21, 'a :$var argument meets a plain named parameter';

my $g = C.new;
$g.rw(1) for ^N;
is $g.t, N * 7, 'an is rw named parameter writes the variable';

my $h = C.new;
$h.keep(3) for ^N;
is $h.t, N * 3, 'a capture takes a :$var argument';

class D {
    has $.t = 0;
    method put($a, Bool :$f = False, Int :$k = 3) { $!t = $!t + ($f ?? $a * 10 !! $a) + $k; self }
}
my $i = D.new;
$i.put(:f, 1) for ^N;
$i.put(2, :k(1)) for ^N;
$i.put(:k(0), 1, :!f) for ^N;
is $i.t, N * 17, 'named parameters read, also before the positional argument';

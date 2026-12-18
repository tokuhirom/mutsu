use Test;

# A small method body with a return spec (`--> Int`, `--> N`, `--> N:D`)
# runs in the slot frame; its result is checked as the lean frame checks it.

plan 14;

class N { has $.v }
class M is N { }
class H {
    method ri($a --> Int) { ($a + 1).Int }
    method rs($a --> Int) { ($a ~ 'x').Str }
    method rn($a --> N) { ($a * 0).Int }
    method rc($a --> N:D) { ($a.Int) }
    method rsub($m --> N) { $m.self }
    method rret($a --> Int) { return ($a + 2).Int }
    method rstr($a --> Str) { ($a ~ 'y').Str }
}
my $o = H.new;

my $s = 0;
$s += $o.ri($_) for ^10;
is $s, 55, '--> Int over repeated calls';
throws-like { for ^3 { $o.rs($_) } }, X::TypeCheck::Return, '--> Int refuses a Str every time';
throws-like { for ^3 { $o.rn($_) } }, X::TypeCheck::Return, '--> N refuses an Int';
throws-like { for ^3 { $o.rc($_) } }, X::TypeCheck::Return, '--> N:D refuses an Int';
isa-ok $o.rsub(M.new), M, '--> N passes a subclass instance';
my $last;
$last = $o.rsub(M.new) for ^5;
isa-ok $last, N, 'subclass instance over repeated calls';
my $r = 0;
$r += $o.rret($_) for ^4;
is $r, 14, 'explicit return checked against --> Int';
is (^3).map({ $o.rstr($_) }).join(','), '0y,1y,2y', '--> Str';

{
    my class N { }
    throws-like { $o.rn(1) }, X::TypeCheck::Return,
        'a caller lexical class of the same name does not change the check';
    isa-ok $o.rsub(M.new), M, 'nor what passes it';
}

class K {
    method a($x --> Int) { ($x + 1).Int }
}
my $k = K.new;
my $t = 0;
$t += $k.a($_) for ^5;
is $t, 15, 'another class, same spec';
my $e = try { $k.a('nope') };
ok !$e.defined, 'a Str argument fails inside the body';
ok $! ~~ Exception, 'and sets $!';
is $k.a(41), 42, 'later calls still work';

# Blocks whose parameters are typed (`Int:D`, `UInt`, `Real`, ...) or have a
# `-` in their name, called often enough for every light call path.
my $n = 0;
sub check($got, $expected, $what) {
    ++$n;
    if $got eqv $expected { say "ok $n - $what" }
    else { say "not ok $n - $what"; note "# got $got.raku(), expected $expected.raku()" }
}
sub last-of(&f) { my $r; $r = f() for ^300; $r }
sub dies(&f) { my $r = 'lived'; { f(); CATCH { default { $r = .^name } } }; $r }
sub nil-of(&f) { f() }

say "1..41";

my &int-d  = -> Int:D $a { $a + 1 };
my &uint-d = -> UInt:D $a, UInt $b-c { $a * $b-c };
my &real   = -> Real:D $x { $x / 2 };
my &numer  = -> Numeric $x { $x + 1 };
my &rat    = -> Rat:D $r { $r.nude.join('/') };
my &bool   = -> Bool:D $b { $b ?? 'yes' !! 'no' };
my &str-d  = -> Str:D $s-t { $s-t ~ '!' };
my &num-d  = -> Num:D $x { $x * 2 };

check last-of({ int-d(4) }), 5, 'Int:D';
check last-of({ int-d(2**70) }), 2**70 + 1, 'Int:D with a big integer';
check last-of({ uint-d(3, 4) }), 12, 'UInt:D and UInt';
check last-of({ uint-d(0, 2**70) }), 0, 'UInt with zero and a big integer';
check last-of({ real(3) }), 1.5, 'Real:D with an Int';
check last-of({ real(3e0) }), 1.5e0, 'Real:D with a Num';
check last-of({ real(1/2) }), 0.25, 'Real:D with a Rat';
check last-of({ real(True) }), 0.5, 'Real:D with a Bool';
check last-of({ numer(1+2i) }), 2+2i, 'Numeric with a Complex';
check last-of({ rat(0.75) }), '3/4', 'Rat:D';
check last-of({ bool(False) }), 'no', 'Bool:D';
check last-of({ str-d('a') }), 'a!', 'Str:D with a hyphen in the name';
check last-of({ num-d(1.5e0) }), 3e0, 'Num:D';
check last-of({ int-d(True) }), 2, 'Int:D with a Bool';
check last-of({ int-d(<5>) }), 6, 'Int:D with an allomorph';

# What the types refuse.
check dies({ int-d('a') }), 'X::TypeCheck::Binding::Parameter', 'Int:D refuses a Str';
check dies({ int-d(Int) }), 'X::Parameter::InvalidConcreteness', 'Int:D refuses a type object';
check dies({ int-d(1.5) }), 'X::TypeCheck::Binding::Parameter', 'Int:D refuses a Rat';
check dies({ uint-d(-1, 2) }), 'X::TypeCheck::Binding::Parameter', 'UInt:D refuses a negative';
check dies({ uint-d(1, -(2**70)) }), 'X::TypeCheck::Binding::Parameter', 'UInt refuses a big negative';
check dies({ real(1i) }), 'X::TypeCheck::Binding::Parameter', 'Real refuses a Complex';
check dies({ real('x') }), 'X::TypeCheck::Binding::Parameter', 'Real refuses a Str';
check dies({ rat(1) }), 'X::TypeCheck::Binding::Parameter', 'Rat refuses an Int';
check dies({ bool(1) }), 'X::TypeCheck::Binding::Parameter', 'Bool refuses an Int';
check dies({ num-d(1) }), 'X::TypeCheck::Binding::Parameter', 'Num refuses an Int';

# A type without a smiley takes its type object.
check last-of({ (-> UInt $u { $u.defined })(UInt) }), False, 'UInt takes its type object';
check last-of({ (-> Real $u { $u.defined })(Num) }), False, 'Real takes the Num type object';

# The parameter is read-only.
check dies({ (-> Int:D $a { $a = 3 })(1) }) ne 'lived', True, 'an Int:D parameter cannot be assigned';
check dies({ (-> UInt:D $a-b { $a-b = 3 })(1) }) ne 'lived', True, 'a UInt:D one cannot';
check dies({ (-> $a-b { $a-b = 3 })(1) }) ne 'lived', True, 'a hyphenated one cannot';

# Hyphens: names, closures, maps, shadowing.
my $a-b = 'outer';
check last-of({ (-> $a-b { $a-b })('inner') }), 'inner', 'a parameter shadows a variable of its name';
check $a-b, 'outer', 'which keeps its value';
check last-of({ (^4).map(-> $x-y { $x-y * 2 }).join(',') }), '0,2,4,6', '.map with a hyphenated parameter';
check last-of({ (^4).map(-> $x-y, $z-w { $x-y * $z-w }).join(',') }), '0,6', 'two of them';
check last-of({ my &mk = -> $in-ner { -> $ou-ter { $in-ner ~ $ou-ter } }; mk('p')('q') }), 'pq', 'captured by an inner block';
check last-of({ (-> $it's { $it's + 1 })(1) }), 2, "an apostrophe in the name";
check last-of({ my @l = 1, 2, 3; (-> $l-l { $l-l.elems })(@l) }), 3, 'an Array bound to a hyphenated parameter';
check last-of({ my @l = 1, 2, 3; my $c = 0; (-> $l-l { $c++ for $l-l })(@l); $c }), 1, 'it is one item';

# Through attributes and methods.
class Gen {
    has &.g;
    method row($n) { (^3).map({ &!g($n, $_, 10) }).join(',') }
    method dot($n) { (^3).map({ self.g.($n, $_, 10) }).join(',') }
}
my $gen = Gen.new(g => -> UInt:D $n, UInt:D $axis, UInt:D $points-per-step { $n * $points-per-step + $axis });
check last-of({ $gen.row(2) }), '20,21,22', 'called through &!g';
check last-of({ $gen.dot(2) }), '20,21,22', 'called through self.g';

# Junctions thread.
check last-of({ so (-> Int:D $a { $a == 2 })(1 | 2) }), True, 'a Junction autothreads';

# A subset of a core name.


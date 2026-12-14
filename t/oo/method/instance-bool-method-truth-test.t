use Test;

# A truth test (`if $obj`, `!$obj`, `?$obj`, `$obj ?? !!`, `while`) on an
# instance runs its class's `Bool` when one is declared, and is definedness
# otherwise. These pin the answers against repeated tests, later
# declarations and errors, since the test is memoized per class.

plan 20;

class Plain { has $.x }
my $p = Plain.new;
my $n = 0;
$n++ if $p for ^5;
is $n, 5, 'an instance without Bool is true';
nok !$p, '! of an instance without Bool';
nok Plain, 'its type object is false';

class Flag {
    has $.on;
    method Bool { $!on }
}
my ($t, $f) = Flag.new(:on), Flag.new(:!on);
my @seen = (^4).map: { ($t ?? 'T' !! 't') ~ ($f ?? 'F' !! 'f') };
is @seen.join(','), 'Tf,Tf,Tf,Tf', 'a user Bool answers every test';
is (!$t, !$f).join(','), 'False,True', '! runs the user Bool';
is ?$f, False, '? runs the user Bool';

class Sub is Flag { }
nok Sub.new(:!on), 'an inherited user Bool answers';

class Over is Flag { method Bool { !callsame } }
ok Over.new(:!on), 'an overriding Bool that calls the parent';

# A Bool that dies unwinds the test.
class Boom { method Bool { die 'no truth' } }
throws-like { if Boom.new { 1 } }, X::AdHoc, message => 'no truth',
    'a dying Bool unwinds the statement';

# A Bool that writes an outer lexical.
my $calls = 0;
class Counted { method Bool { $calls++; True } }
my $c = Counted.new;
for ^3 { my $x = ?$c }
is $calls, 3, 'a Bool that writes an outer lexical runs on each test';

# A built-in role's Bool: a Real class answers through Numeric.Bool.
class R does Real { has $.v; method Bridge { $!v.Num } }
nok R.new(:v(0)), 'a Real of zero is false';
ok R.new(:v(3)), 'a Real of three is true';

# A class declared after another was tested.
nok Flag.new(:!on), 'a tested class still answers';
class Late { method Bool { False } }
nok Late.new, 'a class declared later answers through its own Bool';

# A runtime mixin's Bool.
my $m = Plain.new but role { method Bool { False } };
nok $m, 'a mixed-in Bool answers';
ok $p, 'the unmixed instance is still true';

# A wrapped Bool runs the wrapper.
class W { method Bool { True } }
my $w = W.new;
ok $w, 'true before the wrap';
my $h = W.^find_method('Bool').wrap(-> | { False });
nok $w, 'the wrapper answers';
$h.restore;
ok $w, 'true again once the wrap is restored';

# A multi Bool.
class MB { has $.n; multi method Bool(MB:D:) { $!n > 1 } }
is (MB.new(:n(1)) ?? 'y' !! 'n', MB.new(:n(2)) ?? 'y' !! 'n').join, 'ny',
    'a multi Bool answers';

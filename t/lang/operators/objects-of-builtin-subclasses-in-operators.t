use v6;
use Test;

# Objects of classes derived from built-in types behave as the value they
# hold in the core operators (#24784).

plan 45;

class I is Int { }
class IS is Int { method Str { "VS" } }
class N is Num { }
class S is Str { }
class A is Array { }
class AS is Array { method Str { "AS" } }
class AE is Array { method elems { 7 } }
class H is Hash { }
class HS is Hash { method Str { "HS" } }
class HE is Hash { method elems { 7 } }
class L is List { method Str { "LS" } }
class P is Pair { }
class D is Date { }

my $i = I.new(3);
is (1..$i).elems, 3, '1..$int';
is-deeply (1..$i).List, (1, 2, 3), 'the elements of 1..$int';
is-deeply (0..^$i).List, (0, 1, 2), '0..^$int';
is-deeply ($i..5).List, (3, 4, 5), '$int..5';
is-deeply (^$i).List, (0, 1, 2), '^$int';
is (^$i).elems, 3, '^$int counts its elements';
my @seen;
@seen.push($_) for ^$i;
is-deeply @seen, [0, 1, 2], 'for ^$int';
is (1..$i).sum, 6, 'the sum of 1..$int';
is (1..$i).max.^name, 'I', 'the end of a range is the object';
is "a" x $i, 'aaa', 'x $int';
is (1..5).batch(I.new(2)).elems, 3, '.batch($int)';
is-deeply (1..N.new(2.5e0)).List, (1, 2), '1..$num';
my @shaped[$i];
is +@shaped.shape[0], 3, 'my @a[$int]';
is (^IS.new(3)).elems, 3, 'a Str method does not count';

my $s = S.new(value => "abc");
is %(abc => 1){$s}, 1, 'a Str object is the key it holds';
ok $s ~~ /b/, 'a Str object against a regex';
is "zabc".subst($s, "Q"), 'zQ', '.subst($str)';

my $as = AS.new(1, 2);
is "$as", 'AS', '"$array" uses its Str';
is ~$as, 'AS', '~$array uses its Str';
is $as.join, '12', '.join uses the elements';

my $ae = AE.new(1, 2);
is +$ae, 7, '+$array uses its elems';
is $ae.Int, 7, '.Int uses its elems';
is $ae.end, 6, '.end uses its elems';
is "a" x $ae, 'a' x 7, 'x $array uses its elems';
ok $ae == 7, '== uses its elems';

my $hs = HS.new;
$hs<a> = 1;
is "$hs", 'HS', '"$hash" uses its Str';
is $hs.join, "a\t1", '.join of a hash uses its pairs';
my $he = HE.new;
$he<a> = 1;
is +$he, 7, '+$hash uses its elems';
is $he.Numeric, 7, '.Numeric of a hash uses its elems';
ok $he == 7, '$hash == uses its elems';
is $he + 1, 2 + 5 + 1, '$hash + 1 uses its elems';

my $l = L.new(1, 2);
is "$l", 'LS', '"$list" uses its Str';
is $l.fmt("%d", "-"), '1-2', '.fmt of a list uses its elements';

my $p = P.new("a", 3);
is-deeply ($p,).Hash, {a => 3}, '.Hash of a Pair object';
my %h = $p;
is-deeply %h, {a => 3}, 'my %h = $pair';
my %g;
%g.push($p);
is-deeply %g, {a => 3}, '%h.push($pair)';
is-deeply hash($p, "b", 1), {a => 3, b => 1}, 'hash($pair, ...)';
sub named(:$a) { $a }
is named(|$p), 3, '|$pair is a named argument';

my $d = D.new(2020, 1, 2);
ok $d == Date.new(2020, 1, 2), 'a Date object is its day count';
ok $d < Date.new(2020, 1, 3), 'a Date object compares';
is $d - Date.new(2020, 1, 1), 1, 'a Date object is subtracted from';

class G is Array { method gist { "VG" } }
my $g = G.new(1, 2);
my @bound := $g;
is @bound.gist, 'VG', '.gist of a bound list object';
is @bound.Str, '1 2', '.Str of a bound list object';
is "@bound[]", '1 2', 'a bound list object in a string';
is [@bound,].gist, '[VG]', 'a bound list object in a list';

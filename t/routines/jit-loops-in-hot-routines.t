use Test;

# #23855: a routine that contains loops and `given` runs natively once hot;
# `tests/jit_diff.rs` runs this file with every routine compiled at its first call.

plan 37;

sub hot(&f, |c) { my $r; $r = f(|c) for ^60; $r }

sub c-style($n) { my $s = 0; loop (my $i = 0; $i < $n; $i++) { $s += $i }; $s }
is hot(&c-style, 10), 45, 'a C-style loop';

sub c-last($n) { my $s = 0; loop (my $i = 0; $i < $n; $i++) { next if $i == 2; last if $i == 5; $s += $i }; $s ~ '!' }
is hot(&c-last, 10), '8!', 'with next and last';

sub while-it($n is copy) { my @a; while $n > 0 { @a.push($n); $n-- }; @a.join(',') }
is hot(&while-it, 3), '3,2,1', 'while';

sub until-it($n is copy) { my $c = 0; until $n == 0 { $n--; $c++ }; $c }
is hot(&until-it, 4), 4, 'until';

sub repeat-it($n is copy) { my $c = 0; repeat { $c++; $n-- } while $n > 0; $c }
is hot(&repeat-it, 0), 1, 'repeat while';

sub for-it(@a) { my $s = ''; for @a -> $x { $s ~= $x }; $s }
is hot(&for-it, <a b c>), 'abc', 'for with a parameter';

sub return-from-for(@a) { for @a { return $_ if $_ > 1 }; 'none' }
is hot(&return-from-for, [1, 2, 3]), 2, 'return out of a for';
is hot(&return-from-for, [0, 1]), 'none', 'and past its end';

sub return-from-c($n) { loop (my $i = 0; ; $i++) { return $i if $i * $i >= $n } }
is hot(&return-from-c, 10), 4, 'return out of an endless C-style loop';

sub given-it($x) { my $r = 'none'; given $x { when 1 { $r = 'one' }; when Str { $r = 'str' }; default { $r = 'other' } }; $r }
is hot(&given-it, 1), 'one', 'given / when';
is hot(&given-it, 'a'), 'str', 'when with a type';
is hot(&given-it, 2.5), 'other', 'default';

sub given-value($x) { given $x { when 1 { 'one' }; default { 'other' } } }
is hot(&given-value, 1), 'one', 'the value of a final given';

sub given-return($x) { given $x { when 1 { return 'early' } }; 'late' }
is hot(&given-return, 1), 'early', 'return out of a given';
is hot(&given-return, 2), 'late', 'and past it';

sub labelled($n) {
    my $c = 0;
    ROW: for ^$n -> $i { for ^$n -> $j { next ROW if $j > $i; last ROW if $i == 3; $c++ } }
    $c
}
is hot(&labelled, 6), 6, 'labels across nested loops';

sub outer-control($x) { given $x { next } }
is (do { my $n = 0; for ^60 { outer-control(1); $n++ }; $n }), 0, 'next out of a given reaches the caller\'s loop';

sub dies-inside($n) { for ^$n { die "at $_" if $_ == 2 }; 'ok' }
is hot(sub ($n) { try dies-inside($n); $!.message }, 5), 'at 2', 'an exception out of a loop';

sub warns-inside() { my $r = 0; for ^3 { warn 'w'; $r++ }; $r }
is hot(sub () { my $w = 0; CONTROL { when CX::Warn { $w++; .resume } }; warns-inside() + $w }), 6,
    'a warning inside a loop resumes there';

sub taken($n) { for ^$n { take $_ * 2 } }
is hot(sub ($n) { (gather taken($n)).join(',') }, 4), '0,2,4,6', 'take inside a loop';

sub nested-sub-in-loop(@a) {
    my $n = 0;
    my sub add($v) { $n = $n + $v }
    for @a { my sub twice($v) { add($v); add($v) }; twice($_) }
    $n
}
is hot(&nested-sub-in-loop, [1, 2, 3]), 12, 'a sub declared inside a loop';

class P { has $.v; method up() { $.v + 1 } }
sub meta-ops(@p) { my @u = @p>>.up; my @z = @u Z+ @u; @z.join(',') }
is hot(&meta-ops, [P.new(v => 1), P.new(v => 2)]), '4,6', 'a hyper method call and a zip';

# The other ops such a routine tends to hold.
sub subst-it($s is copy) { $s ~~ s/a/b/; $s ~~ s:g/c/d/; $s }
is hot(&subst-it, 'aacc'), 'badd', 's/// on a copy';

sub do-block($x) { my $r = do { my $y = $x + 1; $y * 2 }; $r + 1 }
is hot(&do-block, 3), 9, 'a do block';

sub do-return($x) { my $r = do { return 'out' if $x; 5 }; $r }
is hot(&do-return, 1), 'out', 'return out of a do block';
is hot(&do-return, 0), 5, 'and its value';

sub do-given($x) { my $r = do given $x { when 1 { 'one' }; default { 'other' } }; "<$r>" }
is hot(&do-given, 1), '<one>', 'do given';
is hot(&do-given, 2), '<other>', 'do given, default';

sub match-it($s) { $s ~~ /(\d+)/ ?? ~$0 !! 'no' }
is hot(&match-it, 'ab12'), '12', 'a regex match and its capture';

sub same($a, $b) { my @r = $a === $b, $a..$b; @r.gist }
is hot(&same, 1, 3), '[False 1..3]', '=== and a range';

sub dyn($o, $m) { my $x = $o; $x."$m"() ~ $x."$m"().chars }
is hot(&dyn, 'ab', 'uc'), 'AB2', 'a method named at run time';

sub slips(@a) { my @b = 0, |@a, 9; my $c = \(|@a, k => 1); @b.elems ~ $c.elems ~ $c<k> }
is hot(&slips, [1, 2]), '421', 'a slip and a capture';

sub on-value($f, $x) { my @f = $f; @f[0]($x) andthen .succ }
is hot(&on-value, -> $v { $v * 2 }, 4), 9, 'a call on a value and andthen';

# A condition whose own `Bool` dies.
class Boom { method Bool { die 'no truth' } }
sub if-boom($c) { my $r = $c ?? 1 !! 2; "ran on $r" }
sub or-boom($c) { my $r = $c || 2; "ran on" }
sub unless-boom($c) { my $n = 0; unless $c { $n++ }; "ran on $n" }
sub message(&f) { my $m = ''; for ^60 { $m = 'no error'; f(Boom.new); CATCH { default { $m = .message } } }; $m }
is message(&if-boom), 'no truth', 'a dying Bool ends ?? !!';
is message(&or-boom), 'no truth', 'and ||';
is message(&unless-boom), 'no truth', 'and unless';

# The same condition in a call of a named sub at its own site.
sub typed-boom($c) { $c ?? 1 !! 2 }
my $boom = Boom.new;
is (do { my $r; $r = (try typed-boom($boom)) // $!.message for ^60; $r }), 'no truth', 'a dying Bool in a sub called by name';

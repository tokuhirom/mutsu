# Subs with named parameters in the specializing tier (ADR-23196 C3).
#
# `use Test` turns the direct sub calls of compiled bodies off, so this file
# prints its own TAP. Every shape runs often enough for its body to be compiled.
my $n = 0;
sub check($got, $want, $what) {
    $n++;
    say ($got eqv $want ?? 'ok' !! 'not ok') ~ " $n - $what";
    note "# got {$got.raku}, expected {$want.raku}" unless $got eqv $want;
}
sub many(&c) { my $last; $last = c() for ^300; $last }

sub plain(:$x, :$y) { $x - $y }
check many({ plain(x => 5, y => 3) }), 2, 'two named arguments';
check many({ plain(y => 3, x => 5) }), 2, 'in the other order';
{ my $x = 9; my $y = 4; check many({ plain(:$x, :$y) }), 5, 'from variables'; }

sub mixed($a, $b, :$scale = 2, :$off = 1) { ($a - $b) * $scale + $off }
check many({ mixed(7, 4) }), 7, 'constant defaults';
check many({ mixed(7, 4, scale => 3) }), 10, 'one given';
check many({ mixed(7, off => 5, 4) }), 11, 'a named one between positionals';
check many({ mixed(7, 4, scale => 3, off => 0) }), 9, 'both given';

sub renamed(Int:D :degree(:$d)!, :index(:$i) = 4) { $d * 10 + $i }
check many({ renamed(d => 1, i => 2) }), 12, 'by the inner name';
check many({ renamed(degree => 1, index => 2) }), 12, 'by the outer name';
check many({ renamed(degree => 3) }), 34, "a rename's default";

sub typeobj(Int :$k, :$m) { ($k.defined ?? 1 !! 0) + ($m.defined ?? 2 !! 0) }
check many({ typeobj() }), 0, 'omitted optional ones are type objects';
check many({ typeobj(k => 1) }), 1, 'one of them given';
check many({ typeobj(m => 1) }), 2, 'the other';
sub which(Int :$k) { $k }
check many({ which() }), Int, "the parameter's own type object";

sub copied(:$v is copy = 1) { $v = $v + 1; $v }
check many({ copied(v => 5) }), 6, 'a store into an `is copy` parameter';
{ my $v = 5; many({ copied(:$v) }); check $v, 5, "which leaves the caller's variable alone"; }
check many({ copied() }), 2, 'and its default';

sub lists(:$l, :$i) { $l[$i] }
{ my @a = 3, 4, 5; check many({ lists(l => @a, i => 1) }), 4, 'an array by name'; }
sub same(:$l) { $l }
{
    my @a = 1, 2;
    my $seen = many({ same(l => @a) });
    @a.push(3);
    check $seen.elems, 3, 'which is shared, not copied';
    check (for same(l => @a) { $_ }).elems, 1, 'and itemized';
}
sub arr(:@xs!) { @xs[0] }
{ my @a = 7, 8; check many({ arr(xs => @a) }), 7, 'an array parameter'; }

# Errors come from the frame, also once the body is compiled.
sub err(&c) { my $m = 'lived'; try { c(); CATCH { default { $m = .^name } } }; $m }
sub msg(&c) { my $m = 'lived'; try { c(); CATCH { default { $m = .message } } }; $m }
many({ renamed(d => 1) });
check msg({ renamed(i => 1) }).contains('degree') || msg({ renamed(i => 1) }).contains('Required'), True, 'a missing required one';
check msg({ plain(x => 1, y => 2, z => 3) }).contains("'z'"), True, 'an unknown name';
check err({ my $d = 'x'; renamed(:$d) }) eq 'lived', False, 'a value of another type';
check plain(|{ x => 8, y => 1 }), 7, 'a slipped hash';
check plain(x => 1, x => 8, y => 1), 7, 'a repeated name: the last one wins';

# A body that calls by name.
sub outer($a, :$s = 2) { my $r = mixed($a, 1, scale => $s); $r + 1 }
check many({ outer(5) }), 10, 'a named call from a compiled body';
check many({ outer(5, s => 3) }), 14, 'with its own named argument passed on';
sub outer2($a) { my $scale = $a + 1; mixed($a, 1, :$scale) }
check many({ outer2(5) }), 25, 'a variable by its own name';

proto sub area(|) {*}
multi sub area(Int:D $w, Int:D $h, :$unit = 1) { area(:$w, :$h, :$unit) }
multi sub area(Int:D :width(:$w)!, Int:D :$h!, :$unit = 1) { $w * $h * $unit }
multi sub area(Str:D $s) { $s.chars }
check many({ area(3, 4) }), 12, 'a multi that calls another candidate by name';
check many({ area(3, 4, unit => 2) }), 24, 'with an optional one';
check many({ area(width => 3, h => 5) }), 15, 'called by name';
check many({ area('four') }), 4, 'and the positional candidate';
sub through($x) { area($x, 2) + area('ab') }
check many({ through(6) }), 14, 'two candidates from one compiled body';
check err({ through(1.5) }) eq 'lived', False, 'no candidate for a later argument';

# Subs that change the caller's variable, and recursion.
sub bump($x is rw, :$by = 1) { $x += $by }
{ my $x = 0; many({ bump($x, by => 2) }); check $x, 600, 'an `is rw` parameter beside a named one'; }
sub fact(:$n, :$acc = 1) { $n <= 1 ?? $acc !! fact(n => $n - 1, acc => $acc * $n) }
check many({ fact(n => 10) }), 3628800, 'recursion by name';
sub typed(:$q --> Int) { $q }
check many({ typed(q => 3) }), 3, 'a return type';
check err({ typed(q => 'x') }) eq 'lived', False, 'which still checks';
my $calls = 0;
sub dflt(:$z = ++$calls) { $z }
many({ dflt() });
check $calls, 300, 'a default with an effect runs once a call';

# A default that runs code, given and omitted.
sub later($a, :$k = $a + 1, :$w is copy = Whatever) { $a * $k + ($w === Whatever ?? 0 !! $w) }
check many({ later(3, k => 5, w => 1) }), 16, 'such a parameter given';
check many({ later(3) }), 12, 'omitted';
check many({ later(3, w => 2) }), 14, 'one of two omitted';
{ my @r; for ^300 { @r.push: $_ %% 2 ?? later(2) !! later(2, k => 1, w => 0) }; check @r.sum, 150 * 6 + 150 * 2, 'both in turn'; }

# A slurpy beside a named parameter, called by name from a warm sub.
sub rest($a, *@r, :$k = 1) { $a * $k + @r.elems }
sub rest-from($x) { rest($x, 7, 8, k => 3) + rest($x, k => 2) }
check many({ rest-from(2) }), 12, 'a sub with a *@r called from a compiled body';

say "1..$n";

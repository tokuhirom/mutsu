# A nested sub that reads, pushes to and stores into the variables of its
# routine runs as a specialized body (#24087): every answer here has to be
# the one the frame gives.  The TAP is written by hand, because a file that
# loads Test does not enter such a body through a direct sub call.

my int $n = 0;
my int $failed = 0;
sub check($got, $expected, $desc) {
    $n++;
    if $got eqv $expected {
        say "ok $n - $desc";
    }
    else {
        $failed++;
        say "not ok $n - $desc";
        say "# got $got.raku(), expected $expected.raku()";
    }
}

say '1..30';

# --- scalar, native and typed reads; the value is read at each call
sub reads(Int $k) {
    my int $len = 5;
    my $any = 'a';
    my Int $typed = 3;
    my sub f(Int:D $x --> Int) { $x < $len ?? $x + $typed !! $len }
    my sub g($s) { $any ~ $s }
    my @r;
    for ^$k -> $i {
        @r.push: f($i % 8);
        if $i == $k - 3 { $len = 2; $any = 'b' }
    }
    (@r.tail(4).List, g('x'), $len)
}
check reads(100), ((3, 4, 2, 2), 'bx', 2), 'an outer scalar is read at each call' for ^2;

# --- two activations of the routine keep their own variables
sub activation($tag, $depth) {
    my $v = $tag;
    my sub get($x) { $v ~ $x }
    my $s = '';
    $s = get($_) for ^30;
    $depth ?? $s ~ '|' ~ activation($tag ~ 'i', $depth - 1) ~ '|' ~ get('end') !! $s
}
check activation('o', 2), 'o29|oi29|oii29|oiend|oend', 'each activation reads its own variable' for ^2;

# --- a sub that escapes its routine
sub counter($start) {
    my int $c = $start;
    my sub get(Int $by) { $c + $by }
    my sub bump(Int $by) { $c = $c + $by; $c }
    (&get, &bump)
}
{
    my ($g1, $b1) = counter(10);
    my ($g2, $b2) = counter(20);
    my $t = 0;
    for ^50 { $t += $g1(1) + $g2(1); $b1(1); }
    check $t, 50 * 32 + (^50).sum, 'an escaped sub reads its own activation';
    check $g1(0), 60, 'and sees what a sibling stored';
}

# --- calls of a sibling in a while condition
sub scan(Str:D $s) {
    my int $len = $s.chars;
    my sub letter(Str $c) { 'a' le $c le 'z' }
    my sub name(Int:D $from) {
        my int $p = $from;
        $p++ while $p < $len && letter($s.substr($p, 1));
        ($s.substr($from, $p - $from).lc, $p);
    }
    my @out;
    my int $at = 0;
    while $at < $len {
        my ($w, $next) = name($at);
        @out.push: "$w:$next";
        $at = $next + 1;
    }
    @out.join(',')
}
check scan('ab cde  f ' x 12).split(',').tail(4).join(','), 'ab:112,cde:116,:117,f:119',
    'a call in a while condition' for ^2;

# A condition that stops the body part way: the frame continues inside it.
sub odd-condition() {
    my @log;
    my sub probe($x) { @log.push($x); $x < 3 }
    my sub walk($k) {
        my $i = 0;
        my $seen = 0;
        while $i < $k && probe($i) && ($i.Str ~ 'x').flip.starts-with('x') { $i++; $seen += 2 }
        "$i/$seen"
    }
    my @r = walk($_ % 6) for ^40;
    my $last = walk(5);
    (@r[0], $last, @log.elems)
}
check odd-condition(), ('3/6', '3/6', 94), 'a condition runs once per test' for ^2;

# --- a remembered search: outer hash, itemized rows, `without`, `//`
sub memo(Str:D $html, *@from) {
    my %memo;
    my int $searches = 0;
    my sub find(Str:D $needle, Int:D $from --> Int) {
        my $known = %memo{$needle};
        if $known.defined && $known[0] <= $from {
            return Int without $known[1];
            return $known[1] if $from <= $known[1];
        }
        $searches++;
        my $at = $html.index($needle, $from);
        %memo{$needle} = [$from, $at // Int];
        $at // Int;
    }
    my @r;
    for @from -> $f {
        my $a = find('>', $f);
        my $b = find('zz', $f);
        @r.push: ($a.defined ?? $a !! 'none') ~ ($b.defined ?? '!' !! '');
        die 'a type object is expected' unless $b === Int;
    }
    (@r.join(','), $searches, %memo<zz>.raku, %memo.elems)
}
check memo('a>b>c>d' ~ ' ' x 40, |(^30)),
    ('1,1,3,3,5,5' ~ ',none' x 24, 5, '$[0, Int]', 2), 'a memo in an outer hash' for ^2;

# --- index with a position
sub places(Str:D $s) {
    my sub at($needle, $from) { $s.index($needle, $from) // 'none' }
    my @r;
    @r = at('b', 0), at('b', 2), at('b', 5), at('b', 6), at('bc', 3), at('é', 0), at('', 2) for ^30;
    @r.List
}
check places('abcab'), (1, 4, 'none', 'none', 'none', 'none', 2), 'index from a position' for ^2;
check places("e\x[301]bcxb"), (1, 4, 'none', 'none', 'none', 0, 2), 'and in graphemes' for ^2;

# --- push onto an outer array
class Tok { has $.kind; has $.text = '' }
class SubTok is Tok { }
sub pushes($k) {
    my Tok @t;
    my Int @i;
    my @u;
    my sub tok(Str:D $s) { @t.push: Tok.new(kind => 'text', text => $s) if $s ne '' }
    my sub any($v) { @u.push: $v }
    my sub whole($v) { @i.push: $v }
    for ^$k { tok($_ %% 2 ?? "t$_" !! ''); any($_); whole($_) }
    @t.push: SubTok.new(kind => 'sub');
    my $err = '';
    try { whole('no'); CATCH { default { $err = .^name } } }
    my $x = 1;
    any($x);
    $x = 2;
    (@t.elems, @t[*-2].text, @t[*-1].^name, @u.elems, @u.tail, @i.sum, $err)
}
check pushes(40), (21, 't38', 'SubTok', 41, 1, 780, 'X::TypeCheck::Assignment'), 'push onto outer arrays' for ^2;

# --- small lists and arrays as the value of a body
sub lists() {
    my int $len = 7;
    my sub pair($a) { ($len, $a) }
    my sub row($a, $b) { [$a, $b] }
    my sub nested($a) { ($a.uc, ($a, $len)) }
    my @r;
    for ^30 { @r = pair($_), row($_, 'x'), nested("k$_") }
    my $w = row(1, 2);
    $w[0] = 9;
    $w.push: 3;
    @r[1][0]++;
    (@r[0].^name, @r[0].List, @r[1].^name, @r[1].List, @r[2].raku, $w.List)
}
check lists(), ('List', (7, 29), 'Array', (30, 'x'), '$("K29", ("k29", 7))', (9, 2, 3)), 'small lists and arrays' for ^2;

# --- an element of a returned list is the variable itself
sub aliases() {
    my @kept;
    my sub f($x) {
        my $v = $x;
        my @l := ($v, $x);
        $v = $v + 1;
        @kept.push: @l[0];
        ($v, $x)
    }
    my $r;
    $r = f($_) for ^30;
    ($r.List, @kept.tail)
}
check aliases(), ((30, 29), 30), 'a list sees a later store to its variable' for ^2;

# --- absent keys: the default of the hash
sub absent() {
    my %plain = a => 1;
    my Int %typed = a => 1;
    my %dflt is default(42) = a => 1;
    my $map = Map.new((a => 1));
    my sub p($k) { %plain{$k} }
    my sub t($k) { %typed{$k} }
    my sub d($k) { %dflt{$k} }
    my sub m($k) { $map{$k} }
    my @r;
    @r = p('a'), p('b'), t('b'), d('b'), m('b') for ^30;
    (@r.raku, %plain.elems)
}
check absent(), ('[1, Any, Int, 42, Any]', 1), 'an absent key' for ^2;

# --- `++` in a body, on native and boxed locals
sub steps() {
    my int $by = 1;
    my sub f(Int $x) { my int $i = $x; my $j = $x; $i++; $j++; $j++; $i + $j * 100 + $by }
    my sub g($x) { my $u; $u++; my $s = $x; $s++; "$u$s" }
    my $r;
    $r = (f($_), g("a$_"), g($_ + 0.5)) for ^30;
    $r
}
check steps(), (3131, '1a30', '130.5'), '++ on locals' for ^2;

# --- recursion through a sibling
sub mutual($k) {
    my int $limit = 3;
    my sub even($x) { $x <= 0 ?? $limit !! odd($x - 1) + 1 }
    my sub odd($x) { $x <= 0 ?? -$limit !! even($x - 1) + 1 }
    even($k)
}
check (mutual($_) for ^30).tail(2).List, (31, 26), 'subs that call each other' for ^2;

# --- after a wrap or a start
sub threaded() {
    my @seen;
    my int $base = 5;
    my sub f($x) { @seen.push: $x + $base; $x + $base }
    f($_) for ^30;
    await start { f(100) };
    f(200) for ^3;
    (@seen.elems, @seen.tail, @seen[30])
}
check threaded(), (34, 205, 105), 'with a second thread' for ^2;

exit $failed ?? 1 !! 0;

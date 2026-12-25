use Test;

# An unhandled Failure throws its exception where an operator or a built-in
# method reads its value (#24096). mutsu answered something instead.

sub failing { fail 'nothing here' }

my @reads =
    '$f cmp 1'                => { $^f cmp 1 },
    '1 cmp $f'                => { 1 cmp $^f },
    '$f before 1'             => { $^f before 1 },
    '1 after $f'              => { 1 after $^f },
    '$f unicmp 1'             => { $^f unicmp 1 },
    '1 coll $f'               => { 1 coll $^f },
    '1 .. $f'                 => { 1 .. $^f },
    '$f ..^ 3'                => { $^f ..^ 3 },
    '1 ^..^ $f'               => { 1 ^..^ $^f },
    '1 minmax $f'             => { 1 minmax $^f },
    'minmax(1, $f)'           => { minmax(1, $^f) },
    '1 ... $f'                => { 1 ... $^f },
    '1, 2 ... $f'             => { 1, 2 ... $^f },
    '$f ... 3'                => { $^f ... 3 },
    '1 ...^ $f'               => { 1 ...^ $^f },
    '"a" ~& $f'               => { "a" ~& $^f },
    '$f ~| "a"'               => { $^f ~| "a" },
    '"a" ~^ $f'               => { "a" ~^ $^f },
    '$f (<=) 1'               => { $^f (<=) 1 },
    '$f (==) 1'               => { $^f (==) 1 },
    '.substr($f)'             => { 'abc'.substr($^f) },
    '.substr(1, $f)'          => { 'abc'.substr(1, $^f) },
    'substr("abc", $f)'       => { substr('abc', $^f) },
    '.contains($f)'           => { 'abc'.contains($^f) },
    '.starts-with($f)'        => { 'abc'.starts-with($^f) },
    '.ends-with($f)'          => { 'abc'.ends-with($^f) },
    '.indices($f)'            => { 'abc'.indices($^f) },
    '.comb($f)'               => { 'abc'.comb($^f) },
    '.comb("a", $f)'          => { 'abc'.comb('a', $^f) },
    '.split($f)'              => { 'abc'.split($^f) },
    '.split("b", $f)'         => { 'abc'.split('b', $^f) },
    '.subst($f, "a")'         => { 'abc'.subst($^f, 'a') },
    '.words($f)'              => { 'abc'.words($^f) },
    '.lines($f)'              => { 'abc'.lines($^f) },
    '.chop($f)'               => { 'abc'.chop($^f) },
    '.indent($f)'             => { 'abc'.indent($^f) },
    '.samecase($f)'           => { 'abc'.samecase($^f) },
    '.head($f)'               => { (1, 2).head($^f) },
    '.tail($f)'               => { (1, 2).tail($^f) },
    '.skip($f)'               => { (1, 2).skip($^f) },
    '.pick($f)'               => { (1, 2).pick($^f) },
    '.roll($f)'               => { (1, 2).roll($^f) },
    '.rotate($f)'             => { (1, 2).rotate($^f) },
    '.rotor($f)'              => { (1, 2).rotor($^f) },
    '.combinations($f)'       => { (1, 2).combinations($^f) },
    '.join($f)'               => { (1, 2).join($^f) },
    '.base($f)'               => { 10.base($^f) },
    '.round($f)'              => { 10.round($^f) },
    '.log($f)'                => { 10.log($^f) },
    'log(10, $f)'             => { log(10, $^f) },
    '.polymod($f)'            => { 10.polymod($^f) },
    '.atan2($f)'              => { 10.atan2($^f) },
    '.roots($f)'              => { 10.roots($^f) },
    '@a[0, $f]'               => { my @a = 1, 2; @a[0, $^f] },
    '@a[$f]'                  => { my @a = 1, 2; @a[$^f] },
    '(^5)[$f .. 3]'           => { (^5)[$^f .. 3] },
    '.AT-POS($f)'             => { my @a = 1, 2; @a.AT-POS($^f) },
    'my @a[$f]'               => { my @a[$^f] },
    'Date.new(2024, $f, 1)'   => { Date.new(2024, $^f, 1) },
    'Duration.new($f)'        => { Duration.new($^f) },
    'Num.new($f)'             => { Num.new($^f) },
    'Instant.from-posix($f)'  => { Instant.from-posix($^f) },
    'IO::Path.new($f)'        => { IO::Path.new($^f) },
    'sleep($f)'               => { sleep($^f) };

plan @reads + 9;

for @reads -> (:key($name), :value(&code)) {
    my $shown = 'no exception';
    {
        my $got = code(failing);
        $got.elems if $got ~~ Iterable;
        CATCH { default { $shown = .message } }
    }
    is $shown, 'nothing here', $name;
}

# What only holds or tests a Failure leaves it alone.
my $f = failing;
is (1, $f).elems, 2, 'a list holds one';
is ($f => 1).^name, 'Pair', 'a pair does';
my @held = $f;
is @held.elems, 1, 'an array does';
@held.push: failing;
is @held.elems, 2, '.push stores one';
nok $f ~~ Int, 'a smartmatch';
nok $f eqv 1, 'eqv';
nok $f.defined, '.defined';
is ($f // 5), 5, '//';
lives-ok { $f.so; $f cmp 1 }, 'a handled one is a value';

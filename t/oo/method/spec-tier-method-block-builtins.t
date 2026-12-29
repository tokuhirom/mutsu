# Blocks inside a compiled method body that call built-in methods and functions
# on their item (`.map(*.chars)`, `.map({ .abs })`, `.map({ sqrt($_) })`), and
# the calls of user code that must not be answered that way.
use Test;

plan 30;

class Point {
    has $.x is rw;
    has $.seen = 0;
    method twice() { $!seen++; $!x * 2 }
    method chars() { $!seen++; 100 + $!x }
}

class Shapes {
    has @.w = <a bcd ef ghij>;
    has @.n = -1, 2, -3, 4;
    method whatever-chars() { @!w.map(*.chars).sum }
    method topic-chars()    { @!w.map({ .chars }).sum }
    method pointy-chars()   { @!w.map(-> $w { $w.chars }).sum }
    method upper()          { @!w.map({ $_.uc }).join('') }
    method topic-abs()      { @!n.map({ .abs }).sum }
    method root()           { @!n.map({ sqrt($_ * $_) }).sum }
    method root-of-topic()  { @!w.map({ sqrt($_) }).join(' ') }
    method root-of-num()    { @!n.map({ sqrt($_) }).elems }
    method long()           { @!w.grep(*.chars > 1).elems }
    method first-long()     { @!w.first(*.chars > 1) }
    method sorted()         { @!w.sort(*.chars).join(' ') }
    method widest()         { @!w.map({ .chars * 2 }).max }
    method strings()        { my @r = @!n.map(*.Str); @r }
    method twice()          { @!w.map({ .twice }).sum }
    method xs()             { my @r = @!w.map(*.x); @r }
    method assign()         { @!w.map({ .=uc }).join(' ') }
    method ints()           { @!w.map({ .Int }).sum }
}

my $s = Shapes.new;
sub hot(&f) { my $r; $r = f() for ^300; $r }

is hot({ $s.whatever-chars }), 10, '.map(*.chars)';
is hot({ $s.topic-chars }), 10, '.map({ .chars })';
is hot({ $s.pointy-chars }), 10, '.map(-> $w { $w.chars })';
is hot({ $s.upper }), 'ABCDEFGHIJ', '.map({ $_.uc })';
is hot({ $s.topic-abs }), 10, '.map({ .abs })';
is hot({ $s.root }), 10, '.map({ sqrt($_ * $_) })';
is hot({ $s.root-of-num }), 4, 'a square root of a negative number is NaN';
is hot({ $s.long }), 3, '.grep(*.chars > 1)';
is hot({ $s.first-long }), 'bcd', '.first(*.chars > 1)';
is hot({ $s.sorted }), 'a ef bcd ghij', '.sort(*.chars)';
is hot({ $s.widest }), 8, '.map({ .chars * 2 }).max';
is-deeply hot({ $s.strings }), ['-1', '2', '-3', '4'], '.map(*.Str) into an array';

# The variable is written, whatever ran before.
my $words = Shapes.new(w => <ab cd>);
is hot({ $words.topic-chars }), 4, 'other items';
is $words.assign, 'AB CD', '.map({ .=uc })';
is $words.w.join(' '), 'AB CD', '... writes the elements';

# Numbers and numeric strings in one list.
my $mixed = Shapes.new(w => [12, 'abc', 1.5, True]);
is hot({ $mixed.topic-chars }), 12, '.chars of mixed scalars';
my $numeric = Shapes.new(w => <4 9 16>);
is hot({ $numeric.root-of-topic }), '2 3 4', 'sqrt of numeric strings';
is hot({ $numeric.ints }), 29, '.Int of numeric strings';
my $bad = Shapes.new(w => ['12', 'zz']);
dies-ok { $bad.ints }, '.Int of a word still fails';

# Objects: their methods run once an item, and accessors read the object.
my @points = (1, 2, 3).map({ Point.new(x => $_) });
my $p = Shapes.new(w => @points);
is hot({ $p.topic-chars }), 306, 'a user method named like a built-in one';
is @points[0].seen, 300, '... runs once a call';
is hot({ $p.twice }), 12, 'a user method';
is @points[2].seen, 600, '... runs once a call';
is-deeply hot({ $p.xs }), [1, 2, 3], 'an accessor';
my @xs = $p.xs;
@xs[0] = 50;
is @points[0].x, 1, 'the array holds copies';
@points[0].x = 7;
is-deeply $p.xs, [7, 2, 3], 'a later value of the attribute';

# A block that prints or counts does so once an item.
class Counting {
    has @.w = <a bb ccc>;
    has $.calls = 0;
    method count() { my $n = 0; my $sum = @!w.map({ $n++; .chars }).sum; $!calls += $n; $sum }
    method absent() { @!w.map({ .chars.no-such-method }).sum }
}
my $c = Counting.new;
is hot({ $c.count }), 6, 'a block with an effect';
is $c.calls, 900, '... has it once an item';
throws-like { $c.absent }, X::Method::NotFound, 'a missing method';

# A built-in method that is replaced. (Rakudo keeps answering a call it has
# already made with the method it found then, so this block has not run yet.)
class Lower {
    has @.w = <A B>;
    method lower() { @!w.map({ .lc }).join }
}
Str.^lookup('lc').wrap(-> $self { '<' ~ $self ~ '>' });
is hot({ Lower.new.lower }), '<A><B>', 'a wrapped built-in method';

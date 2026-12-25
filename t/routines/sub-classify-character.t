# Subs that classify a character (#17971): string comparisons in the machine
# code of a compiled body, and a built-in method of a string or number.
use Test;

plan 25;

my $N = 2400;

sub every(&code, @args) {
    my @r;
    for ^$N -> $i { @r[$i % @args.elems] = code(@args[$i % @args.elems]) }
    @r.join(' ')
}

my sub letter(Str:D $c) { ($c ge 'a' && $c le 'z') || $c eq '-' }
is every({ letter($_) }, ['a', 'm', 'z', 'A', '{', '-', '']), 'True True True False False True False', 'ge, le and eq';

my sub outside(Str:D $c) { $c lt 'b' || $c gt 'y' }
is every({ outside($_) }, <a b m y z>), 'True False False False True', 'lt and gt';

my sub other(Str:D $c) { $c ne 'x' }
is every({ other($_) }, ['x', 'y', 'xx']), 'False True True', 'ne';

my sub constant-first(Str:D $c) { 'b' le $c && 'y' ge $c }
is every({ constant-first($_) }, <a b y z>), 'False True True False', 'a literal on the left';

my sub order(Str:D $a, Str:D $b) { $a lt $b ?? 'less' !! $a gt $b ?? 'more' !! 'same' }
is every({ order($_, 'm') }, <a m z>), 'less same more', 'two parameters';

my sub larger(Str:D $a, Str:D $b) { my $m = $a; $m = $b if $b gt $m; $m eq $a ?? "$m first" !! "$m second" }
is every({ larger($_, 'm') }, <a m z>), 'm second m first z first', 'a variable the body stores into';

my sub chosen(Str:D $a, Str:D $b) { ($a eq 'swap' ?? $b !! $a) eq 'c' }
is every({ chosen(|$_) }, [['c', 'd'], ['swap', 'c'], ['swap', 'd'], ['d', 'c']]), 'True True False False',
    'an operand that a branch picks';

my sub mixed(Str:D $a) { my $m = $a; $m = 5 if $a eq 'n'; $m eq '5' }
is every({ mixed($_) }, <n 5 x>), 'True True False', 'a variable that holds a number now and then';

my sub undefined(Str $c) { $c.defined ?? $c eq 'a' !! 'none' }
is every({ undefined($_) }, ['a', 'b', Str]), 'True False none', 'an undefined argument among strings';

my sub untyped($c) { $c eq '1' }
is every({ untyped($_) }, ['1', 1, 1.5, True, <1>]), 'True True False False True', 'arguments of many types';

is every({ letter($_) }, ["a\x[301]", 'aé', "\x[1F600]"]), 'False True False', 'characters past ASCII';

# Built-in methods of a scalar.
my sub name-char(Str $ch --> Bool:D) {
    return False if $ch eq '';
    my $ord = $ch.ord;
    (0x41 <= $ord <= 0x5A) || (0x61 <= $ord <= 0x7A) || $ch eq '-'
}
is every({ name-char($_) }, ['a', 'Q', '-', '{', '']), 'True True True False False', '.ord, then number comparisons';

my sub size(Str:D $s) { $s.chars }
is every({ size($_) }, ['', 'ab', "e\x[301]"]), '0 2 1', '.chars';

my sub nothing(Str:D $s) { $s.ord.defined }
is every({ nothing($_) }, ['', 'a']), 'False True', '.ord of an empty string is Nil';

my sub shout(Str:D $s) { $s.uc eq 'AB' }
is every({ shout($_) }, ['ab', 'Ab', 'b']), 'True True False', '.uc, compared';

my sub back(Int:D $n) { $n.chr eq 'a' }
is every({ back($_) }, [97, 98]), 'True False', '.chr of a number';

my sub away(Int:D $n) { $n.abs + 1 }
is every({ away($_) }, [-3, 3, 0]), '4 4 1', '.abs of a number';

class Tagged is Str { method ord { 42 }; method chars { 'mine' } }
my sub code(Str:D $s) { $s.ord }
is every({ code($_) }, ['a', Tagged.new(value => 'a')]), '97 42', "a subclass's own method";

class Thing { has $.ord = 7 }
my sub any-ord($s) { $s.ord }
is every({ any-ord($_) }, ['a', Thing.new]), '97 7', 'an accessor of the same name';

{
    my sub infix:<eq>($a, $b) { 'mine' }
    my sub same(Str:D $c) { $c eq 'a' }
    my $r;
    $r = same('b') for ^$N;
    is $r, 'mine', 'a user eq in scope takes the call';
}

{
    use MONKEY-TYPING;
    augment class Str { method vowel { self eq any(<a e i o u>) ?? 'yes' !! 'no' } }
    my sub vowel(Str:D $c) { $c.vowel }
    is every({ vowel($_) }, <a b>), 'yes no', 'a method an augment adds';
}

{
    my sub warm(Str:D $s) { $s.flip }
    is every({ warm($_) }, <ab cd>), 'ba dc', '.flip before a wrap';
    my $handle = Str.^find_method('flip').wrap(-> |c { 'wrapped' });
    my sub cold(Str:D $s) { $s.flip }
    is every({ cold($_) }, <ab cd>), 'wrapped wrapped', '.flip under a wrap';
    Str.^find_method('flip').unwrap($handle);
    my sub after(Str:D $s) { $s.flip }
    is every({ after($_) }, <ab cd>), 'ba dc', 'and after it';
}

# A character scanner in the shape of the issue.
sub words(Str:D $text) {
    my int $len = $text.chars;
    my sub scan(Int:D $from) {
        my int $probe = $from;
        $probe++ while $probe < $len && letter($text.substr($probe, 1));
        $probe
    }
    my @w;
    my $at = 0;
    while $at < $len {
        my $end = scan($at);
        @w.push($text.substr($at, $end - $at)) if $end > $at;
        $at = $end + 1;
    }
    @w
}
is words('some well-known words, twice ' x 200).elems, 800, 'a scanner over a text';

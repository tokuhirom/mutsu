use Test;

# A clause of comparisons with literals is answered as its code would answer.

plan 47;

sub answers($label, &call, @values, @accepted) {
    # Often enough for the call to be planned and its body compiled.
    for 1, 400 -> $n {
        my @got;
        for ^$n { @got = @values.grep(-> $v { (try { call($v); True }) // False }) }
        is-deeply @got.map(*.raku).list, @accepted.map(*.raku).list, "$label, called $n times";
    }
}

class C {
    method both($x where { $_ > 0 && $_ < 5 }) { $x }
    method either($x where { $_ < 0 || $_ > 5 }) { $x }
    method words($x where { not $_ %% 2 and $_ > 3 }) { $x }
    method three($x where { $_ > 0 && $_ < 9 && $_ != 4 }) { $x }
    method chain($x where { 0 < $_ < 5 }) { $x }
    method star($x where 0 <= * < 5) { $x }
    method even($x where * %% 2) { $x }
    method own($x where $x > 0 && $x <= 5) { $x }
    method str($x where { $_ eq 'a' || $_ eq 'b' }) { $x }
    method other($x where { $_ ne 'a' }) { $x }
    method junction($x where 'a' | 'b' | 'c') { $x }
    method numbers($x where 1 | 4) { $x }
    method range($x where 1..4) { $x }
    method open($x where 0^..^4) { $x }
    method group($x where ($_ > 3)) { $x }
    # `&&` is not curried: the second closure alone is the clause.
    method last($x where * > 2 && * < 5) { $x }
    method minus($x where { !($_ > 3) }) { $x }
    method coerced(Int() $x where { $_ eq '3' }) { $x }
    method text(Str() $x where 'a' | '5') { $x }
    method zero($x where { $_ %% 0 }) { $x }
}
sub both($x where { $_ > 0 && $_ < 5 }) { $x }
sub junction($x where 'a' | 'b') { $x }
multi pick($x where { $_ > 0 && $_ < 5 }) { 'small' }
multi pick($x where 'a' | 'b') { 'letter' }
multi pick($x) { 'other' }

my $o = C.new;
my @n = -1, 0, 1, 2, 3, 4, 5, 6, 2.5, 4e0, 10**20, '3', <4>;
my @s = 'a', 'b', 'c', 'd', '', 'ab';

answers 'both',   { $o.both($^v) },   @n, (1, 2, 3, 4, 2.5, 4e0, '3', <4>);
answers 'either', { $o.either($^v) }, @n, (-1, 6, 10**20);
answers 'words',  { $o.words($^v) },  @n, (5,);
answers 'three',  { $o.three($^v) },  @n, (1, 2, 3, 5, 6, 2.5, '3');
answers 'chain',  { $o.chain($^v) },  @n, (1, 2, 3, 4, 2.5, 4e0, '3', <4>);
answers 'star',   { $o.star($^v) },   @n, (0, 1, 2, 3, 4, 2.5, 4e0, '3', <4>);
answers 'even',   { $o.even($^v) },   @n, (0, 2, 4, 6, 4e0, 10**20, <4>);
answers 'own',    { $o.own($^v) },    @n, (1, 2, 3, 4, 5, 2.5, 4e0, '3', <4>);
answers 'numbers', { $o.numbers($^v) }, @n, (1, 4, 4e0, <4>);
answers 'range',  { $o.range($^v) },  @n, (1, 2, 3, 4, 2.5, 4e0, '3', <4>);
answers 'open',   { $o.open($^v) },   @n, (1, 2, 3, 2.5, '3');
answers 'group',  { $o.group($^v) },  @n, (4, 5, 6, 4e0, 10**20, <4>);
answers 'last',   { $o.last($^v) },   @n, (-1, 0, 1, 2, 3, 4, 2.5, 4e0, '3', <4>);
answers 'minus',  { $o.minus($^v) },  @n, (-1, 0, 1, 2, 3, 2.5, '3');
answers 'zero',   { $o.zero($^v) },   (1, 2), ();
answers 'the coerced value', { $o.coerced($^v) }, ('03', '3', 3, '4'), ('03', '3', 3);
answers 'a coerced number',  { $o.text($^v) },    (5, 6, 'a'), (5, 'a');
answers 'str',    { $o.str($^v) },    @s, ('a', 'b');
answers 'other',  { $o.other($^v) },  @s, ('b', 'c', 'd', '', 'ab');
answers 'junction', { $o.junction($^v) }, @s, ('a', 'b', 'c');
answers 'a number against letters', { $o.junction($^v) }, (1, 2), ();
answers 'a sub',  { both($^v) },      @n, (1, 2, 3, 4, 2.5, 4e0, '3', <4>);
answers 'a sub of letters', { junction($^v) }, @s, ('a', 'b');

is (pick($_) for 1, 4, 5, 'a', 'c').join(' '), 'small small other letter other', 'multi candidates';

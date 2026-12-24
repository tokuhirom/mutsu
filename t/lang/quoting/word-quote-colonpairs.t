use Test;

# Colonpairs and vulgar fractions as words of a word quote (#23646).

plan 27;

is-deeply qww{a :b<c> d}, ('a', (b => 'c'), 'd'), 'a colonpair is a word of qww';
is-deeply qqww{a :b<c> d}, ('a', (b => 'c'), 'd'), '... and of qqww';
is-deeply <<a :b<c> d>>, ('a', (b => 'c'), 'd'), '... and of << >>';
is-deeply «a "b c" :d(3)», ('a', 'b c', (d => 3)), 'beside a quoted word';
is-deeply «a:b d», ('a', (:b), 'd'), 'a colonpair splits off the word before it';
is-deeply qww{:b<c>:d e}, ((b => 'c'), (:d), 'e'), 'two that touch are two words';
is-deeply qww{:!b e}, ((:!b), 'e'), 'a negated one';
is-deeply qww{:3a b}, ((:3a), 'b'), 'one with a number';
is-deeply qww{a::b d}, ('a:', (:b), 'd'), 'the second colon of two starts one';
is-deeply qww{http://x d}, ('http://x', 'd'), 'neither is an address';
is-deeply qww{a: b}, ('a:', 'b'), 'a colon alone is text';
is-deeply qww{\:b e}, ('\:b', 'e'), 'an escaped colon is text';
is-deeply qw{a :b<c> d}, ('a', ':b<c>', 'd'), 'qw reads no colonpairs';
is-deeply <a :b d>, ('a', ':b', 'd'), 'neither does < >';
is-deeply qww{:16<ff> d}, (':16<ff>', 'd'), 'a radix number is text of qww';
is-deeply qqww{:b}, (:b), 'a lone colonpair is the pair itself';
is-deeply qww{b}, ('b',), 'a lone word is a list';

{
    my $x = 5;
    my @y = 2, 3;
    is-deeply «a :$x b», ('a', (:$x), 'b'), 'a variable colonpair';
    is-deeply «a:@y b», ('a', (:@y), 'b'), '... with an array';
    is-deeply qqww{:b($x) $x}, ((b => 5), IntStr.new(5, '5')).map({ $_ ~~ IntStr ?? .Str !! $_ }).List,
        'an argument is an expression';
}

isa-ok <½>, RatStr, 'a vulgar fraction alone is a RatStr';
isa-ok <½ x>[0], RatStr, 'one among other words is a RatStr';
is <½ x>[0], '½', '... with its own text';
isa-ok <1½ x>[0], Str, 'digits before it make a plain word';
nok <1½ x>[0] ~~ Numeric, '... that is no number';
is-deeply <1/٣>, 1/3, 'digits of another script in a denominator';
is-deeply <-½ -$x -">, ('-½', '-$x', '-"'), 'a leading minus is text';

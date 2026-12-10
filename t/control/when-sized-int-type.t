use Test;

# A native type object (`uint8`, `int`, `str`) accepts only itself: a plain
# value, an Int type object or an Int subclass never matches it, whether the
# match is `when`, `.ACCEPTS`, `.grep` or `~~` (#20929).

plan 14;

class SP is Int {}

sub pick($t) {
    given $t {
        when uint8 { 'u8' }
        when SP    { 'sp' }
        default    { 'def' }
    }
}

is pick(SP),  'sp',  'when uint8 does not match an Int subclass type object';
is pick(Int), 'def', 'when uint8 does not match Int';
is pick(5),   'def', 'when uint8 does not match a small Int value';
is pick(300), 'def', 'when uint8 does not match an out-of-range Int';
is pick(uint8), 'u8', 'when uint8 matches uint8 itself';

nok SP ~~ uint8, 'SP ~~ uint8 is False';
nok uint8.ACCEPTS(5), 'uint8.ACCEPTS(5) is False';
ok  int.ACCEPTS(int), 'int.ACCEPTS(int) is True';
is-deeply (1, 2, 3).grep(int).List, (), '.grep(int) keeps no plain value';
is (1, 2).first(uint8), Nil, '.first(uint8) finds nothing';
nok 5 ~~ any(uint8, Str), 'a junction of native types does not accept 5';

my str $s = 'a';
is (given $s { when str { 'str' }; default { 'def' } }), 'def',
    'when str does not match a str variable read by value';

sub f(int $p) { given $p { when int { 'int' }; default { 'def' } } }
is f(3), 'def', 'when int does not match a native int parameter topic';

my $m = uint8;
is (given 7 { when $m { 'u8' }; default { 'def' } }), 'def',
    'when with a native type object in a variable';

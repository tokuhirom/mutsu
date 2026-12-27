use Test;

# Operators under metaoperators and in brackets: their precedence, what they
# compute, and what they refuse.

plan 47;

# A hyper operator binds like the operator it is made of.
is-deeply 1 + [3, 4] »*» 2, 3, '+ is looser than »*»';
is-deeply [3, 4] »*» 2 »+» 1, [7, 9], '»*» is tighter than »+»';
is-deeply [3, 4] »+» 1 »*» 2, [5, 6], '... on either side';
is-deeply [2, 3] »**» 2 »**» 1, [4, 9], '»**» is right-associative';
is-deeply [10, 20] »-» 1 »-» 2, [7, 17], '»-» is left-associative';
is-deeply 3 ~ [3, 4] »+» 1, '34 5', '~ is looser than »+»';
is-deeply ([1, 2] »==» [1, 3] »+» 0), [True, False], '»==» is looser than »+»';
is-deeply ([1, 0] »||» 5), [1, 5], '»||»';
is-deeply ((1, 2) »=>» 3 + 1), (1 => 4, 2 => 4), '»=>» is looser than +';

# A reversed comparison is no assignment.
{
    my @a = 1, 2, 3;
    is-deeply @a »R<=» 2, [False, True, True], '»R<=»';
    is-deeply @a »R>=» 2, [True, True, False], '»R>=»';
    is-deeply @a »R==» 2, [False, True, False], '»R==»';
    is-deeply @a, [1, 2, 3], '... stores nothing';
    is-deeply (1, 2, 3) »R!=» 2, (True, False, True), '»R!=» of a List';
}

# Bracketed infixes.
is-deeply (1 [!=] 2), True, '[!=]';
is-deeply (1 [!=] 1), False, '[!=] of equal numbers';
is-deeply (1 [?^] 2), False, '[?^]';
is-deeply (1 [?|] 2), True, '[?|]';
is-deeply (0 [?&] 2), False, '[?&]';

# The collations.
is-deeply (<a c> Zunicmp <b b>).List, (Less, More), 'Zunicmp';
is-deeply (<a c> »coll» <b b>), (Less, More), '»coll»';
is-deeply ('a' Runicmp 'b'), More, 'Runicmp';

# Integer operators refuse what the plain ones refuse.
throws-like { (NaN,) »+&» 3 }, X::Numeric::CannotConvert, '»+&» of NaN';
throws-like { (Inf Zlcm 3).eager }, X::Numeric::CannotConvert, 'Zlcm of Inf';
throws-like { [+|] NaN, 3 }, X::Numeric::CannotConvert, '[+|] of NaN';

# A triangle reduction of nothing is empty.
for ([\or]), ([\and]), ([\xor]), ([\//]), ([\&&]), ([\andthen]) -> $none {
    is-deeply $none.List, (), 'an empty triangle reduction';
}

# `».?` answers Nil for a missing method.
ok ("abc"».?no-such-method)[0] =:= Nil, '».? of a missing method';

# Shift counts.
is 7 +< 3, 56, '+<';
is 0 +< 2 ** 62, 0, 'zero shifted by a wide count';
is -7 +> 2 ** 62, -1, 'a right shift by a wide count';
throws-like { 7 +< 2 ** 31 }, Exception, message => /'out of range'/, 'a result that is too big';
throws-like { 7 +> 2 ** 64 }, Exception, message => /'Cannot unbox 65 bit wide bigint'/,
    'a count that is no native integer';

# A sequence from a Bool stops at an endpoint its first step passes.
is-deeply (True ... 1/3).List, (True,), 'True ... 1/3';
is-deeply (False ... 0.5).List, (False,), 'False ... 0.5';
is-deeply (True ... 0).List, (True, False), 'True ... 0';

# A `by` block whose second parameter may be left out computes a key.
is (3, 1, 2).max(-> $x, $y? { -$x }), 1, '.max with an optional parameter';
is (3, 1, 2).min(-> $x, $y = 9 { $x }), 1, '.min with a default';
is-deeply (3, 1, 2).minmax(-> $x, $y? { -$x }), 3..1, '.minmax';
is-deeply (5, 3, 1).sort(-> $x, $y = 9 { $x }).List, (1, 3, 5), '.sort';
is-deeply (3, 1, 2).sort({ $^b <=> $^a }).List, (3, 2, 1), 'two placeholders compare';

# An infinity lies above every Pair.
is-deeply max(Inf, (a => 2)), Inf, 'max of Inf and a Pair';
is-deeply ((a => 2), -Inf).sort.List, (-Inf, (a => 2)), 'sort of a Pair and -Inf';

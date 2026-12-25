use Test;

# An operator declared in a class body or a sub is the one `Z[op]` and `X[op]`
# call, also when other code reads the lazy result (#24207).
plan 7;

class Reader {
    method all(Sequence:D $s)   { $s.eager }
    method first-two($s)        { $s[^2] }
}

class WithOperator is Reader {
    only infix:<second>(Mu \a, Mu \b) { b }
    only infix:<joined>(Mu \a, Mu \b) { "{a}{b}" }

    method zip(+@t)    { self.all: ((1, 2, 3) Z[second] @t.map({ $_ })) }
    method endless     { self.first-two: (1..*) Z[joined] (5..*) }
    method three-lists { self.first-two: (1..*) Z[joined] (5..*) Z[joined] (8..*) }
    method cross(+@t)  { (1 xx *) X[second] @t }
}
is WithOperator.zip(<a b c>).join(' '), 'a b c', 'a method of the parent class reads the zip';
is WithOperator.endless.join(' '), '15 26', 'a zip of endless lists';
is WithOperator.three-lists.join(' '), '158 269', 'a zip of three lists';
is WithOperator.cross(<a b c>)[^4].join(' '), 'a b c a', 'a lazy cross';

class WithMulti is Reader {
    multi infix:<kind>(Int \a, Mu \b) { "int{b}" }
    multi infix:<kind>(Str \a, Mu \b) { "str{b}" }
    method kinds { self.first-two: (1, 'x', |(1..*)) Z[kind] (5..*) }
}
is WithMulti.kinds.join(' '), 'int5 str6', 'a multi operator dispatches for each row';

sub zip-of-sub { sub infix:<second>(\a, \b) { b }; (1 xx *) Z[second] <a b> }
is zip-of-sub().join(' '), 'a b', 'an operator of a sub, read after the sub returned';
sub cross-of-sub { sub infix:<second>(\a, \b) { b }; (1 xx *) X[second] <a b> }
is cross-of-sub()[^3].join(' '), 'a b a', 'the same for a cross';

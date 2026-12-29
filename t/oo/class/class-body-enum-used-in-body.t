use Test;

# The enums and subsets of a class body, used by the statements of a body that
# declares no variable (#25457).

plan 17;

my @got;

class B1 { my enum E <aa bb>; @got.push: aa, bb.value, E.^name }
is @got[0], 'aa', 'a key of a `my enum`';
is @got[1], 1, 'its value';
like @got[2], /E $/, 'the enum';

@got = ();
class B2 { enum E <aa bb>; @got.push: bb }
is @got[0], 'bb', 'a key of an `our` enum';

@got = ();
class B3 { my subset Small of Int where * < 5; @got.push: 3 ~~ Small, 7 ~~ Small }
is-deeply @got, [True, False], 'a subset';

@got = ();
grammar B4 { my enum E <aa bb>; @got.push: aa }
is @got[0], 'aa', 'in a grammar';

@got = ();
my class B5 { my enum E <aa bb>; @got.push: bb }
is @got[0], 'bb', 'in a lexical class';

@got = ();
class B6 {
    my enum E <aa bb>;
    if 1 { @got.push: aa.value }
    @got.append: (1, 2).map({ bb + $_ });
    my sub f(E $x) { $x.key }
    @got.push: f(bb), "{aa}", EVAL('bb');
}
is @got[0], 0, 'in a block';
is @got[1, 2], '2 3', 'in the block of a .map';
is @got[3], 'bb', 'as an argument';
is @got[4], 'aa', 'in a string';
is @got[5], 'bb', 'in an EVAL';

{
    my enum F <aa bb>;
    constant cc = 9;
    my @got;
    class B7 { my enum E <bb aa cc>; @got.push: aa.value, cc.value }
    is @got, '1 2', 'a key hides one of an enum and a constant around the class';
    is (aa.value, cc), '0 9', 'and those are back after it';
}

throws-like 'class B8 { say kk; my enum E <kk> }', X::Undeclared::Symbols,
    'a key used before its enum';
throws-like 'class B9 { my enum E <ee>; ee }; ee', X::Undeclared::Symbols,
    'a key used after the class';
throws-like 'class B10 { say Late; my subset Late of Int }', X::Undeclared::Symbols,
    'a subset used before its declaration';

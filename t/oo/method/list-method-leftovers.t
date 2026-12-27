use Test;

# Methods of lists that answered differently from Rakudo.

plan 46;

# A shaped array is Cool like any other array.
{
    my @s[2] = 65, 66;
    is @s.uc, '65 66', '.uc of a shaped array';
    is-deeply @s.words.List, ('65', '66'), '.words';
    is @s.chars, 5, '.chars';
    is @s.flip, '66 56', '.flip';
    is @s.ord, 54, '.ord';
    is-deeply @s.ords.List, (54, 53, 32, 54, 54), '.ords';
    is @s.trim, '65 66', '.trim';
    is @s.abs, 2, '.abs is of the number of elements';
    is-approx @s.sqrt, 2.sqrt, '.sqrt too';
    my @m[2;2] = (1, 2), (3, 4);
    is @m.uc, '1 2 3 4', '.uc of two dimensions';
}

# A list in a Scalar.
is $(65, 66).chrs, 'AB', '.chrs of an itemized List';
is $[65, 66].chrs, 'AB', '.chrs of an itemized Array';

# Counts from the end of a list without an end.
is-deeply (1..*).head(*-1).head(3).List, (1, 2, 3), '.head(*-1) of an endless Range';
is-deeply (1..*).head(*).head(3).List, (1, 2, 3), '.head(*)';
is-deeply (1..*).tail(*-1).head(3).List, (2, 3, 4), '.tail(*-1)';
is-deeply (1...*).tail(*-1).head(3).List, (2, 3, 4), '.tail(*-1) of an endless sequence';
is-deeply (1...*).head(*).head(3).List, (1, 2, 3), '.head(*) of an endless sequence';
is-deeply (1..*).head(-1).List, (), '.head(-1) takes nothing';
is-deeply (1...*).head(-1).List, (), '.head(-1) of an endless sequence takes nothing';
throws-like { (1..*).skip(*-2) }, X::Cannot::Lazy, '.skip(*-2) is .tail(2)';
throws-like { (1..*).tail(2) }, X::Cannot::Lazy, message => 'Cannot tail a lazy list',
    'the message of .tail';

# :hammer
is-deeply set(<a>).flat(:hammer).List, (a => True,), '.flat(:hammer) of a Set';
is bag(<a a b>).flat(:hammer).elems, 2, 'of a Bag';
is-deeply Buf.new(1, 2).flat(:hammer).List, (1, 2), 'of a Buf';

# A native array keeps its type.
{
    my int @i = 3, 1, 2;
    my num @n = 1e0, 2e0;
    my str @s = <b a>;
    is-deeply @i.deepmap(* + 1), array[int].new(4, 2, 3), '.deepmap of an int array';
    is-deeply @n.deepmap(* + 1), array[num].new(2e0, 3e0), 'of a num array';
    is-deeply @s.deepmap(*.uc), array[str].new('B', 'A'), 'of a str array';
    is-deeply @i.deepmap(*.Str), ('3', '1', '2'), 'a List when an element does not fit';
    is-deeply [@i, 4].deepmap(* + 1)[0], array[int].new(4, 2, 3), 'an int array in an Array';
}

# .sum adds as infix:<+> does.
{
    subset Small of Int where * < 10;
    enum Color <red green>;
    class MyInt is Int { }
    for Int, Rat, Num, Bool, UInt, Small, Color, MyInt, Order -> \type {
        throws-like { (1, type).sum }, X::Numeric::Uninitialized, "(1, {type.^name}).sum";
    }
    throws-like { 1 + Small }, X::Numeric::Uninitialized, '1 + a subset of Int';
    throws-like { Color + 1 }, X::Numeric::Uninitialized, 'an enumeration + 1';
    throws-like { [Int, 1].sum }, X::Numeric::Uninitialized, 'an element of an Array';
    throws-like { sum(1, Int) }, X::Numeric::Uninitialized, 'sum as a routine';
    is (quietly (1, Str).sum), 1, 'a Str only warns';
    is (quietly (1, Any).sum), 1, 'an Any only warns';
    my Int @holes;
    @holes[2] = 3;
    is @holes.sum, 3, 'elements that were never assigned add nothing';
}

{
    my $told = '';
    my @s[2] = 65, 66;
    {
        CONTROL { when CX::Warn { $told = .message; .resume } }
        @s.contains('5');
    }
    is $told, 'Calling \'.contains\' on a Array, did you mean \'$item (elem) @list\'?',
        '.contains of a shaped array warns';
}

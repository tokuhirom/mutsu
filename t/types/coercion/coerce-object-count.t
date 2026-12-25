use Test;

# An object given to a built-in as a count or a position is asked for its
# number (#24272).

plan 7;

class I { method Int { 1 } }
class Two {
    method Int { 2 }
    method Real { 2 }
    method Numeric { 2 }
}

subtest 'methods that ask .Int' => {
    plan 6;
    is 'abc'.substr(I.new), 'bc', 'substr';
    is 'abc'.chop(I.new), 'ab', 'chop';
    is 'abc'.indent(I.new), ' abc', 'indent';
    is-deeply (1..3).skip(I.new).List, (2, 3), 'skip';
    is-deeply (1, 2).combinations(I.new).List, ((1,), (2,)), 'combinations';
    is (1, 2, 3).AT-POS(I.new), 2, 'AT-POS';
}

subtest 'methods that ask for another number' => {
    plan 5;
    is-deeply (1..5).head(Two.new).List, (1, 2), 'head';
    is-deeply (1, 2, 3).tail(Two.new).List, (2, 3), 'tail';
    is-deeply (1..4).rotor(Two.new).List, ((1, 2), (3, 4)), 'rotor';
    is-deeply (7, 7, 7).roll(Two.new).List, (7, 7), 'roll';
    is 'abc'.substr(0, Two.new), 'ab', 'the length of substr';
}

subtest 'the routines' => {
    plan 4;
    is substr('abc', I.new), 'bc', 'substr';
    is substr('abcd', I.new, Two.new), 'bc', 'substr with a length';
    is chop('abc', I.new), 'ab', 'chop';
    is-deeply head(Two.new, (1, 2, 3)).List, (1, 2), 'head';
}

subtest 'the object is asked once' => {
    plan 3;
    my $asked = 0;
    my class Counting {
        method Int { $asked++; 1 }
    }
    my $text = 'abc'.substr(Counting.new);
    is $asked, 1, 'by substr';
    $asked = 0;
    my $item = (1, 2, 3).AT-POS(Counting.new);
    is $asked, 1, 'by AT-POS';
    $asked = 0;
    my @rest = [1, 2].skip(Counting.new);
    is $asked, 1, 'by skip';
}

subtest 'an object without the method' => {
    plan 3;
    my class Bare { }
    dies-ok { 'abc'.substr(Bare.new) }, 'substr';
    dies-ok { (1..5).skip(Bare.new).List }, 'skip';
    dies-ok { (1..5).head(Bare.new).List }, 'head';
}

# A role's method with a raw invocant takes the object itself.
class Named { has $.name }
my @stored;
role RawAt {
    method AT-POS(\SELF: $key) is rw {
        Proxy.new(FETCH => -> $ { $key.name }, STORE => -> $, $v { @stored.push($key.name => $v) })
    }
}
class WithRole does RawAt { }
my $with = WithRole.new;
$with.AT-POS(Named.new(:name<c>)) = 2;
is-deeply @stored, [c => 2], 'a composed AT-POS that is assigned to gets the object';

# An object of an `Int` subclass is its number.
class MyInt is Int { }
is-deeply ((1, 2, 3).head(MyInt.new(2)), (1..5).skip(MyInt.new(4)), "abcd".chop(MyInt.new(1)), (1, 2, 3).AT-POS(MyInt.new(1))).map(*.gist).List,
    ("(1 2)", "(5)", "abc", "2"), 'an object of an Int subclass';

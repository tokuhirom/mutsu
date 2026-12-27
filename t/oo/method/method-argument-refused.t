use v6;
use Test;

# Arguments that a core method can neither read nor call are refused with the
# error rakudo gives; a few others were read wrongly (#24826).

class O { }

sub message(&code) {
    my $result = try code();
    $result.so if $result ~~ Failure;
    $! ?? $!.message.subst(/\s+/, ' ', :g) !! 'lived';
}

my $cursor = /"No such method '!cursor_start' for invocant of type 'Int'"/;

subtest 'a regex is code, called with a value that is no cursor' => {
    for (
        '(1,2,3).head(/x/)', '[1,2,3].tail(/x/)', '(1,2,3).pick(/x/)', '(1,2).min(/x/)',
        '(1,2).max(:by(/x/))', '(1,2).minmax(/x/)', '(1,2,3).classify(/x/)', 'classify(/x/, 1, 2)',
        'my $list = [1, 2]; $list.min(/x/)',
        '(1,2,3).toggle(/x/).eager', '<a b>.Set.roll(/x/)', '<a b>.Bag.roll(/x/)', 'Bool.pick(/x/)',
        '/x/(5)',
    ) -> $code {
        like message({ EVAL $code }), $cursor, $code;
    }
    like message({ /x/("a") }), /"'!cursor_start' for string 'a'"/, 'a string';
    like message({ /x/() }), /'Too few positionals passed; expected 1 argument but got 0'/, 'no argument';
    like message({ /x/(1, 2) }), /'Too many positionals passed; expected 1 argument but got 2'/, 'two arguments';
    is [].min(/x/), Inf, 'nothing to call it with: min';
    is [].max(/x/), -Inf, 'nothing to call it with: max';
}

subtest 'an enum type samples as many values as the code says' => {
    enum E <a b c>;
    is E.pick({ 1 }).elems, 1, 'pick';
    is E.pick(* - 1).elems, 2, 'the code gets the number of values';
    like message({ E.pick(/x/) }), $cursor, 'pick with a regex';
    like message({ E.roll(/x/) }), /'Cannot resolve caller Numeric(Regex:D: )'/, 'roll with a regex';
    like message({ Bool.roll({ 1 }) }), /'Cannot resolve caller Numeric(Block:D: )'/, 'roll with a block';
}

subtest 'the code of .tail and .skip gets 0 and answers what to skip' => {
    is-deeply (1, 2, 3).tail(* - 2).List, (3,), 'a negative answer';
    is-deeply (1, 2, 3).tail({ 0 }).List, (1, 2, 3), 'zero keeps a list whole';
    is-deeply (1..5).tail({ 3 }).List, (1, 2, 3, 4, 5), 'and so does a positive answer';
    is-deeply (1, 2, 3).tail({ -1.5 }).List, (2, 3), 'the answer is an Int';
    like message({ [1, 2, 3].tail({ 2 }) }), /'Cannot resolve caller Numeric(Block:D: )'/,
        'an Array reads the code as a number then';
    is-deeply (1, 2, 3).skip(* - 2).List, (2, 3), 'skip';
    is-deeply (1, 2, 3).skip({ 3 }).List, (), 'skip with a positive answer';
}

subtest 'classify and categorize name what they were given' => {
    like message({ (1, 2).classify(5) }), /'Int:D, List:D, :as(Callable)'/, 'a List';
    like message({ [1, 2].classify(5) }), /'Int:D, Array:D, :as(Callable)'/, 'an Array';
    like message({ (1, 2).classify(Int) }), /'classify-list(' .* 'Int:U, List:D'/, 'a type object';
    like message({ (1, 2).categorize(O.new) }), /'categorize-list(' .* 'O:D, List:D'/, 'an object';
}

subtest 'Nil as a condition of .toggle is false' => {
    is-deeply (1, 2, 3).toggle(Nil).List, (), 'alone';
    is-deeply (1, 2, 3).toggle(* < 2, Nil).List, (1,), 'after another';
}

subtest 'objects and code' => {
    class Own { method repeated { "own" } }
    is repeated(Own.new).elems, 0, 'repeated($obj) does not ask the method of the object';
    dies-ok { "a" xx O.new }, 'xx with an object';
    dies-ok { 5.fmt(O.new) }, 'fmt with an object';
    class Fixed does Real { has $.v; method Bridge { $.v.Num } }
    is-approx 2.exp(Fixed.new(v => 1.5)), 2.25, 'a Real of the program keeps its fraction in .exp';
    is-approx 5.7.round(Fixed.new(v => 0.5)), 5.5, 'and in .round';
    like message({ (1..5).roll(O.new) }), /'Cannot resolve caller roll(Range:D: O:D)'/, 'Range.roll';
    like message({ (3, 1).sort(5) }), /'Cannot resolve caller sort('/, 'sort with a number';
}

done-testing;

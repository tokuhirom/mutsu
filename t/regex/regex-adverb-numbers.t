use Test;

# Numbers, negation and repetition of regex adverbs (#23721).

plan 34;

is "ABC".match(/:i(1) abc/), 'ABC', '.match, :i(1) at the start';
nok "ABC".match(/:i(0) abc/), ':i(0)';
is "ABC".match(rx/:ignorecase(1) abc/), 'ABC', ':ignorecase(1)';
is "ABC".match(/:999i abc/), 'ABC', ':999i';
nok "ABC".match(/:0i abc/), ':0i';
is "1abc".match(/:i(1) abc/), 'abc', 'the number is not a group';
is "1abc".match(/:i(1) abc/).list.elems, 0, 'and captures nothing';
is "a b".match(/:s(1) a b/), 'a b', ':s(1)';
nok "a b".match(/:s(1) :s(0) ab/), ':s(1) and then off';
is "aab".match(/:r(0) a* ab/), 'aab', ':r(0)';
nok "aab".match(/:r(1) a* ab/), ':r(1)';
is "abc".match(/:i(1) :my $x = 'b'; a $x c/), 'abc', 'before a declaration';

is "ABC" ~~ m:1i/abc/, 'ABC', 'm:1i';
is "ABC" ~~ m:999i/abc/, 'ABC', 'm:999i';
is "ABC" ~~ m:1ignorecase/abc/, 'ABC', 'm:1ignorecase';
nok "ABC" ~~ m:0i/abc/, 'm:0i';
is "ABC" ~~ rx:1i/abc/, 'ABC', 'rx:1i';
is "a b" ~~ m:1s/a b/, 'a b', 'm:1s';
nok "aab" ~~ m:1r/a* ab/, 'm:1r';
is "aab" ~~ rx:0r/a* ab/, 'aab', 'rx:0r';
is "ä" ~~ m:1m/a/, 'ä', 'm:1m';
nok "ä" ~~ m:0m/a/, 'm:0m';

nok "ABC" ~~ m:i:!i/abc/, 'a later :!i wins';
nok "ABC" ~~ m:1i:0i/abc/, 'a later :0i wins';
is "ABC" ~~ m:0i:1i/abc/, 'ABC', 'a later :1i wins';

is ("aa" ~~ m:1g/a/).elems, 2, 'm:1g';
is ("aa" ~~ m:0g/a/).Str, 'a', 'm:0g';
is ("aa" ~~ m:!g/a/).Str, 'a', 'm:!g';
is ("aa" ~~ m:g(0)/a/).Str, 'a', 'm:g(0)';

{
    my $x = "ABC";
    $x ~~ s:0i/abc/z/;
    is $x, 'ABC', 's:0i';
    $x ~~ s:0ii/abc/z/;
    is $x, 'ABC', 's:0ii';
    $x ~~ s:1ii/abc/xyz/;
    is $x, 'XYZ', 's:1ii';
    my $a = "aa";
    $a ~~ s:0g/a/z/;
    is $a, 'za', 's:0g';
}
throws-like 'm:i(1)/abc/', X::Value::Dynamic, message => /'Adverb i value must be known at compile time'/, 'm:i(1) is refused';

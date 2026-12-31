use Test;

# The argument of a subrule, a repetition count and an interpolated block see
# the captures so far as Match objects, with their own captures (#25914).

plan 16;

grammar Base {
    token head { "MSG " <size> }
    token size { \d+ }
    token payload($n) { . ** {$n} }
}

grammar Issue is Base { token TOP { <head> ' ' {} <payload(+$<head><size>)> } }
is Issue.parse('MSG 3 abc')<payload>, 'abc', 'a capture inside of another one';
nok Issue.parse('MSG 3 abcd'), '... decides how much is read';

grammar Call is Base { token TOP { <head> ' ' {} <payload(+$<head>.<size>)> } }
is Call.parse('MSG 3 abc')<payload>, 'abc', 'with a method call';

grammar Colon is Base { token TOP { <head> ' ' {} <payload: +$<head><size>> } }
is Colon.parse('MSG 3 abc')<payload>, 'abc', 'the argument behind a colon';

grammar Alias is Base { token TOP { <head> ' ' {} <p=.payload(+$<head><size>)> } }
is Alias.parse('MSG 3 abc')<p>, 'abc', 'a subrule with an alias';

grammar Ahead is Base { token TOP { <head> ' ' {} <?payload(+$<head><size>)> .* } }
ok Ahead.parse('MSG 3 abc'), 'a lookahead';
nok Ahead.parse('MSG 4 abc'), '... that does not match';

grammar Numbered is Base { token TOP { (<size>) ' ' {} <payload(+$0<size>)> } }
is Numbered.parse('3 abc')<payload>, 'abc', 'a numbered capture';

grammar Deep is Base {
    token TOP  { <head> ' ' {} <payload(+$<head><in><size>)> }
    token head { "MSG " <in> }
    token in   { <size> }
}
is Deep.parse('MSG 3 abc')<payload>, 'abc', 'two levels down';

grammar Made is Base {
    token TOP  { <head> ' ' {} <payload($<head>.made)> }
    token head { "MSG " <size> { make +$<size> } }
}
is Made.parse('MSG 3 abc')<payload>, 'abc', 'what the capture made';

grammar Whole is Base {
    token TOP { <head> ' ' {} <payload($<head>)> }
    token payload($head) { . ** {+$head<size>} }
}
is Whole.parse('MSG 3 abc')<payload>, 'abc', 'the capture itself is the argument';

grammar Count is Base { token TOP { <head> ' ' {} $<rest>=[. ** {+$<head><size>}] } }
is Count.parse('MSG 3 abc')<rest>, 'abc', 'a repetition count';

grammar Several is Base { token TOP { <size>+ % ',' ' ' {} <payload(+$<size>[1])> } }
is Several.parse('1,3 abc')<payload>, 'abc', 'one of several captures';

grammar Single is Base { token TOP { <size>+ % ',' ' ' {} <payload(+$<size>[0])> } }
is Single.parse('3 abc')<payload>, 'abc', '... of a repeated one that matched once';

{
    my token size { \d+ }
    my token head { "MSG " <size> }
    my token payload($n) { . ** {$n} }
    ok 'MSG 3 abc' ~~ /^ <head> ' ' {} <payload(+$<head><size>)> $/, 'a plain regex';
}

ok 'aa-aa' ~~ /^ $<x>=[a+] '-' {} "$<x>" $/, 'a capture in a string';

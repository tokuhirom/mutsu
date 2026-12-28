use Test;

plan 3;

grammar G {
    token TOP { \d+ }
    token three($n = 3) { \d ** {$n} }
}
is ~G.parse('12', args => Empty), '12', 'args => Empty passes no argument';
is ~G.subparse('12345', :rule<three>, args => Empty), '123', 'the default stands';
is ~G.subparse('12345', :rule<three>, args => (2,)), '12', 'an argument is passed';

use Test;

plan 8;

grammar ArgumentedPlan {
    token TOP { <item('a')> <.item('b')> }
    token item($letter) { $letter }
}

my $first = ArgumentedPlan.parse('ab');
ok $first, 'a pattern with argumented calls matches';
is $first<item>.Str, 'a', 'the capturing call keeps its Match';
nok $first<item>[1]:exists, 'the silent call does not add a capture';
nok ArgumentedPlan.parse('ac'), 'the silent call evaluates its argument';

my $second = ArgumentedPlan.parse('ab');
ok $second, 'the cached plan still matches';
is $second<item>.Str, 'a', 'the cached plan preserves the capture';

grammar AtPosition {
    token TOP { <at(1)> 'b' }
}
ok AtPosition.subparse('ab', :pos(1)), 'literal at-position stays an assertion';
nok AtPosition.subparse('ab', :pos(0)), 'literal at-position rejects another position';

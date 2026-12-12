use Test;

plan 7;

my $left = 'AXB' ~~ /^ 'A'+ %% $<sep> =['X'] 'B' $/;
ok $left, 'a separator alias allows space before its equals sign';
is $left<sep>.head.Str, 'X', 'the following atom is captured apart from the suffix';

my $right = 'AXA' ~~ /^ 'A'+ % $<sep>= ['X'] $/;
ok $right, 'a separator alias allows space after its equals sign';
is $right<sep>.head.Str, 'X', 'a single-percent separator still records its capture';

my $trailing = 'AXAX' ~~ /^ 'A'+ %% $<sep> = ['X'] $/;
ok $trailing, 'a double-percent separator can end on a spaced alias';
is $trailing<sep>.map(*.Str).join(','), 'X,X', 'both separator matches are captured';
nok 'AXAX' ~~ /^ 'A'+ % $<sep> = ['X'] $/,
    'a single-percent separator still requires an item after it';

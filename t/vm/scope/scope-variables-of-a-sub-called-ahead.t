use Test;

# A sub that runs before a `my` statement of its scope uses the scope's own
# variable, and a sub in a block of an `EVAL` its block's (#24254).

plan 13;

is do { my @r = (^3).map({ ahead() }); my $v = 30; sub ahead { $v++ }; @r.join(',') },
    '0,1,2', 'one variable for each call in a do block';
is do { step(); step(); my $v = 30; my $before = $v; sub step { $v++ }; step(); "$before $v" },
    '30 31', 'the statement assigns to it';
is do { add(1); my @v; add(2); sub add($x) { @v.push($x) }; @v.join(',') },
    '1,2', 'an array keeps what the call stored';
is do { put-in(); my %v; sub put-in { %v<a> = 1 }; %v.elems }, 1, 'and so does a hash';
is do { my $v = 1; my $r = do { inner(); my $v = 5; sub inner { $v = 9 }; $v }; "$r $v" },
    '5 1', 'an outer variable of the name is left alone';
{
    my @r = (^3).map({ in-block() });
    my $v = 30;
    sub in-block { $v++ }
    is @r.join(','), '0,1,2', 'a bare block';
}

sub run-it(&c) { c() }
is run-it({ EVAL 'my $x = 5; { sub get { $x }; get() }' }), 5,
    'a sub in a block of an EVAL that a routine runs';
is run-it({ EVAL 'my $x = 5; my $y = 6; { sub get { $x + $y }; get() }' }), 11, 'two variables';
is run-it({ EVAL 'my $x = 5; { sub set { $x = 7 }; set(); $x }' }), 7, 'a store';
sub again($n) { EVAL 'my $x = $n; { sub get { $x }; again($n - 1) if $n; get() }' }
is again(2), 2, 'a recursive routine keeps its own';

module Around {
    my module Mid { our grammar In { token TOP { a+ } }; our sub word { 'w' }; our $v = 3 }
    our sub parsed { Mid::In.parse('aa').Str }
    our sub word { Mid::word() }
    our sub value { $Mid::v }
}
is Around::parsed(), 'aa', 'a grammar of a `my module` in a module, from outside';
is Around::word(), 'w', 'a sub of it';
is Around::value(), 3, 'a variable of it';

use Test;

plan 25;

# An element store reaches the containers of a list that a Seq holds, but the List that .List, .list and .cache answer refuses it.

is do { my @a=1,2; my $r := (@a[0,1], @a[0,1]); try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (@a[0,1], @a[0,1]); try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (@a[0,1], @a[0,1]).List; try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (@a[0,1], @a[0,1]).List; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined); try { $r[1] = 72 }; (@a).gist }, '[72 (Any)]',
    'my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined); try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined).List; try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined).List; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined).List; try { $r[1] = 72,73 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined).List; try { $r[1] = 72,73 }';
is do { my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined).list; try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined).list; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined).cache; try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (@a[0,1], @a[0,1]).grep(*.defined).cache; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (1..3).map({ @a[0,1] }).List; try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (1..3).map({ @a[0,1] }).List; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (1..3).map({ @a[0,1] }).List; try { $r[1] = 72 }; ($!.^name).gist }, 'X::Assignment::RO',
    'my @a=1,2; my $r := (1..3).map({ @a[0,1] }).List; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (1..3).map({ @a[0,1] }); try { $r[1] = 72 }; (@a).gist }, '[72 (Any)]',
    'my @a=1,2; my $r := (1..3).map({ @a[0,1] }); try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (1..3).map({ @a[0,1] }); try { $r[1] = 72,73 }; (@a).gist }, '[72 73]',
    'my @a=1,2; my $r := (1..3).map({ @a[0,1] }); try { $r[1] = 72,73 }';
is do { my @a=1,2; my $r := (1..3).map({ @a[0,1] }).list; try { $r[1] = 72,73 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (1..3).map({ @a[0,1] }).list; try { $r[1] = 72,73 }';
is do { my @a=1,2; my $r := (1..3).map({ @a }).List; try { $r[1] = 72,73 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (1..3).map({ @a }).List; try { $r[1] = 72,73 }';
is do { my @a=1,2; my $r := (1..3).map({ @a }).List; try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (1..3).map({ @a }).List; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (@a,@a); try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (@a,@a); try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (@a,@a).List; try { $r[1] = 72,73 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (@a,@a).List; try { $r[1] = 72,73 }';
is do { my @a=1,2; my $r := (1..3).map({ @a }); try { $r[1] = 72 }; (@a).gist }, '[72]',
    'my @a=1,2; my $r := (1..3).map({ @a }); try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (1..3).map({ (@a[0],@a[1]) }).List; try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (1..3).map({ (@a[0],@a[1]) }).List; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (1..3).map({ (@a[0],@a[1]) }); try { $r[1] = 72 }; (@a).gist }, '[72 (Any)]',
    'my @a=1,2; my $r := (1..3).map({ (@a[0],@a[1]) }); try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (1..3).map({ @a[0,1] }).reverse; try { $r[1] = 72 }; (@a).gist }, '[72 (Any)]',
    'my @a=1,2; my $r := (1..3).map({ @a[0,1] }).reverse; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (1..3).map({ @a[0,1] }).List; try { $r[1,2] = 72,73 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (1..3).map({ @a[0,1] }).List; try { $r[1,2] = 72,73 }';
is do { my @a=1,2; my $r := (1..3).map({ @a[0,1] }); try { $r[0,1] = 72,73 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (1..3).map({ @a[0,1] }); try { $r[0,1] = 72,73 }';
is do { my @a=1,2; my $r := (do for 1..3 { @a[0,1] }).List; try { $r[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (do for 1..3 { @a[0,1] }).List; try { $r[1] = 72 }';
is do { my @a=1,2; my $r := (gather { take @a[0,1] }).List; try { $r[0] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; my $r := (gather { take @a[0,1] }).List; try { $r[0] = 72 }';
is do { my @a=1,2; try { (1..3).map({ @a[0,1] }).List[1] = 72 }; (@a).gist }, '[1 2]',
    'my @a=1,2; try { (1..3).map({ @a[0,1] }).List[1] = 72 }';

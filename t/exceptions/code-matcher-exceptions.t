use Test;

# The exception of a code matcher leaves `~~`, `when`, `.grep` and the other
# places that smartmatch (#23232). It used to read as "no match".
plan 27;

sub message(&code) { try code(); $!.?message // 'lived' }

my &g = { die 'code' };
is message({ 1 ~~ { die 'block' } }), 'block', '~~ with a block';
is message({ 1 !~~ { die 'block' } }), 'block', '!~~ with a block';
is message({ 1 ~~ &g }), 'code', '~~ with a code variable';
is message({ infix:<~~>(1, &g) }), 'code', 'the routine form';
is message({ 1 ~~ any({ die 'any' }) }), 'any', 'an any junction';
is message({ 1 ~~ none({ die 'none' }) }), 'none', 'a none junction';
is message({ 1 ~~ (1 & { die 'all' }) }), 'all', 'an all junction';
is message({ (1 | 2) ~~ { die 'topic' } }), 'topic', 'a junction topic';
is message({ given 1 { when { die 'when' } { 2 } } }), 'when', 'when';
is message({ (1, 2, 3).first({ die 'first' }) }), 'first', 'first';
is message({ (gather for 1..3 { take $_ if ({ die 'ff' }) ff 3 }).eager }), 'ff', 'ff';
is message({ (k => { die 'pair' }).ACCEPTS((k => 1)) }), 'pair', 'Pair.ACCEPTS';
is message({ 'foo bar'.wordcase(where => { die 'wc' }) }), 'wc', 'wordcase(:where)';

# The topic does not bind.
throws-like { 1 ~~ -> Str $x { True } }, X::TypeCheck::Binding::Parameter, '~~ with a typed parameter';
sub typed(Str $x) { True }
throws-like { 1 ~~ &typed }, X::TypeCheck::Binding::Parameter, '~~ with a typed sub';
throws-like { (1, 2).grep(-> Str $x { True }).eager }, X::TypeCheck::Binding::Parameter, 'grep';
is message({ 1 ~~ -> $a, $b { True } }),
    'Too few positionals passed; expected 2 arguments but got 1', 'two parameters';

# A code without a positional is called without the topic.
ok 1 ~~ -> { 5 }, 'no parameter';
ok 1 ~~ -> :$a { !$a }, 'a named parameter';
nok 1 ~~ -> *%a { %a.elems }, 'a slurpy hash';
ok 1 ~~ -> *@a { @a.elems }, 'a slurpy array takes the topic';

# The body runs once.
my $runs = 0;
try 1 ~~ { $runs++; die 'x' };
is $runs, 1, 'the body runs once';

# Control flow leaves the matcher too.
my @seen;
for 1..3 { $_ ~~ { next if $_ == 2; True }; @seen.push: $_ }
is-deeply @seen, [1, 3], 'next in a matcher';
sub early { 1 ~~ { return 9 }; 4 }
is early(), 9, 'return in a matcher';

# A Supply whose grep dies quits.
my $quit;
Supply.from-list(1, 2).grep({ die 'supply' }).tap(-> $ { }, quit => { $quit = .message });
is $quit, 'supply', 'Supply.grep on an eager supply';
$quit = Nil;
my $supplier = Supplier.new;
$supplier.Supply.grep({ die 'live' }).tap(-> $ { }, quit => { $quit = .message });
$supplier.emit(1);
is $quit, 'live', 'Supply.grep on a live supply';

is (1, 2, 3).grep({ $_ > 1 }).List, (2, 3), 'a matcher that lives';

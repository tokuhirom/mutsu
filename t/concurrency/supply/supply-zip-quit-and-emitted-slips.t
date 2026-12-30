use Test;

plan 11;

# A tap of SUPPLY as text: what it emitted, then how it ended.
sub seen($supply) {
    my @seen;
    $supply.tap({ @seen.push(.raku) }, done => { @seen.push('done') },
        quit => { @seen.push('quit ' ~ .^name ~ ' ' ~ .message) });
    @seen.join(' ')
}

my $dies = supply { die "x" };
is seen($dies.zip($dies)), 'quit X::AdHoc x', '.zip hands on the quit of a supply block';
my $later = supply { emit 1; die "x" };
like seen($later.zip($later)), / 'quit X::AdHoc x' $ /, '.zip of a block that dies after a value';
like seen($later.zip-latest($later)), / 'quit X::AdHoc x' $ /, '.zip-latest too';

my $numbers = supply { emit 1; emit 2; emit 3 };
my $letters = supply { emit "a"; emit "b" };
is seen($numbers.zip($letters)), '$(1, "a") $(2, "b") done', '.zip of two on-demand supplies';
is seen($numbers.zip($letters, :with(&infix:<~>))), '"1a" "2b" done', '.zip with :with';

my $runs = 0;
my $counted = supply { $runs++; emit 1 };
my $zipped = $counted.zip($numbers);
is $runs, 0, '.zip does not run the block before a tap';
$zipped.tap({;});
$zipped.tap({;});
is $runs, 2, 'and each tap runs it again';

my @one = 1,;
is seen(supply { emit |@one }), '1 done', 'emit takes a slip of one value';
is seen(supply { emit |(5,) }), '5 done', 'also of a list in parentheses';
my @two = 1, 2;
like seen(supply { emit |@two }), /^ 'quit X::AdHoc Too many positionals'/, 'two values are too many';
my @none;
like seen(supply { emit |@none }), /^ 'quit X::AdHoc Too few positionals'/, 'and none are too few';

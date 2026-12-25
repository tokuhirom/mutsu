use Test;

# A feed is the loosest infix: looser than the comma, assignment, the word
# logicals and a listop's arguments (#23908).
plan 38;

my @fed;
sub t(|c) { @fed.push: c.list.raku; |c }
sub fed(&code) { @fed = (); code(); @fed.join('|') }

is fed({ my $z = 5, 6 ==> t(); is $z, 5, 'the variable takes the first item' }),
    '((5, 6),)', 'a scalar declaration feeds its whole list';
is fed({ my @z = 5, 6 ==> t(); is-deeply @z, [5, 6], 'an array declaration' }),
    '([5, 6],)', 'an array declaration feeds the array';
is fed({ my $z = 1 and 2 ==> t(); is $z, 1, 'a declaration with a word logical' }),
    '(2,)', 'a word logical is tighter';
is fed({ my $z := 5 ==> t(); is $z, 5, 'a bound declaration' }), '(5,)', 'a binding is tighter';
is fed({ our $o = 5, 6 ==> t(); is $o, 5, 'an our declaration' }), '((5, 6),)', 'our';
like fed({ my ($p, $q) = 5, 6 ==> t(); is "$p $q", '5 6', 'a signature' }),
    /5 .* 6/, 'a signature feeds the list';
{
    my $left = '';
    is fed({
        my $z will leave { $left = 'left' } = 5 ==> t();
        is $z ~ $left, '5', 'a will trait waits for the end of the block';
    }), '(5,)', 'a declaration with a will trait';
    is $left, 'left', 'and runs then';
}

my $p;
is fed({ $p = 5, 6 ==> t(); is $p, 5, 'an assignment' }), '((5, 6),)', 'an assignment feeds its list';
is fed({ $p := 7 ==> t(); is $p, 7, 'a bind' }), '(7,)', 'a bind is tighter';
is fed({ my $x = 3; $x += 4 ==> t(); is $x, 7, 'a compound assignment' }), '(7,)', '+=';

sub returns { return 1, 2 ==> t() }
is-deeply returns(), (1, 2), 'return leaves before the feed';
is fed({ is-deeply (gather { take 1, 2 ==> t() }).List, ((1, 2),), 'take takes its list' }),
    '((1, 2),)', 'and its value is fed';
is fed({ [+] 1, 2 ==> t() }), '(3,)', 'a reduction';

is fed({ f => 3 ==> t() }), '(:f(3),)', 'a pair is fed as a positional';
is fed({ a => 1 ==> t() }), '(:a(1),)', 'braces with a feed are a block';
is fed({ my @x = 1, 2, 3; is-deeply @x[0, 1 ==> t()].flat.List, (1, 2), 'a subscript' }),
    '((0, 1),)', 'a feed in a subscript';
is fed({ my %h; %h{'a', 'b' ==> t()} }), '(("a", "b"),)', 'a feed in a hash subscript';
is fed({ my $q = :a(1, 2 ==> t()) }), '((1, 2),)', 'a feed in a pair value';
is fed({ Nil for 1, 2 ==> t() }), '((1, 2),)', 'a feed after a for modifier';

for ('1, 2 ==> Int', '1, 2 ==> 5', '1, 2 ==> { 3 }', '1, 2 ==> my ($a, $b)') -> $code {
    dies-ok { EVAL $code }, "$code is refused";
}
throws-like { EVAL 'sub s(*@a) { }; 1, 2 ==> &s' }, Exception,
    message => /'may not sink values into a code object'/, 'a code object is refused';

{
    my $log = '';
    {
        my $z will leave { $log ~= 'left' } = 5, 6;
        $log ~= $z;
        my $w will leave { $log ~= 'w' } = 7 and 8;
        $log ~= $w;
    }
    is $log, '57wleft', 'a will trait before a list or a word logical runs';
}

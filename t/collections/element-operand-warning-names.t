use Test;

# The warning about an undefined operand names the element it came from
# (issue #23183).

sub warning(&code) {
    my @seen;
    {
        code();
        CONTROL { when CX::Warn { @seen.push(.message.lines[0]); .resume } }
    }
    @seen.join('|')
}

my @hole;
@hole[1] = 1;
my %h = a => Any;
my $v;

like warning({ my $ = @hole[0] + 1 }), /'@hole[0]'/, 'an element beside an operator';
like warning({ my $ = [+] @hole }), /'@hole[0]'/, 'a reduction';
like warning({ my $ = (@hole >>+>> 1).List }), /'@hole[0]'/, 'a hyper operator';
like warning({ my $ = (-«@hole).List }), /'@hole[0]'/, 'a hyper prefix';
like warning({ my $ = (-«%h).Hash }), /'%h'/, 'a hyper prefix of a hash';
like warning({ my $ = (-«($v, 1)).List }), /'$v'/, 'a hyper prefix of a list of variables';
like warning({ (($v, 1) Z+ (1, 1)).eager }), /'$v'/, 'a zip';
like warning({ (($v, 1) X+ (1,)).eager }), /'$v'/, 'a cross';
is warning({ my $ = [+] 1, 2 }), '', 'defined elements do not warn';
is ([+] 1, 2, 3), 6, 'the value of a reduction is unchanged';
is-deeply (1, 2) Z+ (3, 4), (4, 6).Seq, 'the value of a zip is unchanged';

done-testing;

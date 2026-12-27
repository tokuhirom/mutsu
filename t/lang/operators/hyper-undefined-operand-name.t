use Test;

# The warning about an undefined operand of a hyper operator names its variable.

plan 8;

sub warned(&code) {
    my @names;
    CONTROL {
        when CX::Warn {
            @names.push: ~(.message ~~ / 'value' \s* <( .*? )> \s* 'of type' /);
            .resume;
        }
    }
    my $ = code().raku;
    @names.unique.join(',');
}

my @a = 1, 2;
my $p;
my %h;
my @u;
is warned({ @a »+» $p }), '$p', 'the right operand';
is warned({ $p «*« @a }), '$p', 'the left operand';
is warned({ @a »-» %h<k> }), q[%h{'k'}], 'a hash element';
is warned({ @a »-» @u[3] }), '@u[3]', 'an array element';
{
    my @b = Any, 2;
    is warned({ @b »+» $p }), '@b,$p', 'beside an undefined element';
}
{
    my @b = 1, 2;
    is warned({ @b »+=» $p }), '$p', 'a hyper assignment';
    is-deeply @b, [1, 2], '... which adds 0';
}
sub f($x) { warned({ @a »+» $x }) }
is f(Any), '', 'a readonly parameter has no container to name';

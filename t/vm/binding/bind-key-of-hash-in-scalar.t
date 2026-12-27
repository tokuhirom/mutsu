use Test;

# `BIND-KEY` and `BIND-POS` on the Hash or Array in a scalar bind the element
# and leave the scalar alone (#25231, Slippy::Semilist).

plan 9;

my $c = {};
my $m = 5;
$c.BIND-KEY(2, $m);
$c<2> = 42;
is-deeply $c, { 2 => 42 }, 'the element is bound';
is $m, 42, 'to the variable';

my $alias := $c;
$alias.BIND-KEY(3, my $n = 6);
$alias<3> = 43;
is $n, 43, 'through an alias too';
is $c<3>, 43, 'and seen in the scalar';

my $p = [];
$p.BIND-POS(0, my $o = 1);
$p[0] = 9;
is $o, 9, 'BIND-POS binds an array\'s';

my %h;
{ my $inner = 5; my $view = %h; $view.BIND-KEY(1, $inner) }
%h{1} = 44;
is-deeply %h, (my % = 1 => 44), 'the binding outlives the block of its variable';

sub path(\SELF, *@keys) is raw {
    my $current = SELF;
    for @keys {
        $current.BIND-KEY($_, Hash.new) unless $current.EXISTS-KEY($_);
        $current := $current.AT-KEY($_);
    }
    $current.return-rw
}
my %deep;
path(%deep, 'a', 'b')<c> = 1;
is-deeply %deep<a><b><c>, 1, 'a walk that makes the levels it lacks stores below the hash';
is %deep.keys.join, 'a', 'and the hash has the first level';
is-deeply path(%deep, 'a', 'b'), %deep<a><b>, 'a second walk finds it';

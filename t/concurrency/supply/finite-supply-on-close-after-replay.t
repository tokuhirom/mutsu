use v6;
use Test;

# The `.on-close` callbacks of a finite Supply replayed into a `whenever` run
# once the replay ends: the tap is closed (#21768, FireFly's SSE stream).

plan 3;

my $closed = 0;
my @got;
react { whenever Supply.from-list(<a b>).on-close({ $closed++ }) { @got.push: $_ } }
is @got.join(' '), 'a b', 'the values are delivered';
ok $closed, 'on-close ran once the react whenever finished';

my $closed2 = 0;
my $upstream = Supply.from-list(<x>).on-close({ $closed2++ });
my $body = supply { whenever $upstream -> $v { emit $v } };
react { whenever $body { } }
ok $closed2, 'on-close ran for a source a supply block replayed';

use Test;

# A bare `done` inside a sub that a `supply` body calls completes that
# supply, as rakudo's `done` does: it ends the innermost active supply, not
# only one written lexically in the block (#20277).

plan 4;

sub finish { done }

my @got;
my $done = False;
supply { emit 1; finish(); emit 2 }.tap({ @got.push($_) }, done => { $done = True });
is-deeply @got, [1], 'the supply stops at the done';
ok $done, 'and its tap sees done';

sub inner-done { done }
my @w;
my $wdone = False;
supply {
    whenever Supply.from-list(1, 2, 3) { emit $_; inner-done() if $_ == 2 }
}.tap({ @w.push($_) }, done => { $wdone = True });
is-deeply @w, [1, 2], 'a done in a sub a whenever calls ends the supply';

try { done };
is $!.^name, 'X::ControlFlow', 'a done with no supply or react is still X::ControlFlow';

use Test;

# A CLOSE phaser of a `react` block runs once, when the block ends (#23973).

plan 10;

my @log;
react {
    my $x = 5;
    whenever Supply.from-list(1, 2) { @log.push: $_; $x++ }
    CLOSE { @log.push: "close$x" }
}
is @log, [1, 2, 'close7'], 'it runs after the supplies are done and sees the variables of the block';

@log = ();
react { done; CLOSE { @log.push: 'close' } }
is @log, ['close'], 'it runs after a "done" in the body';

@log = ();
try { react { die 'z'; CLOSE { @log.push: 'close' } } }
is $!.message, 'z', 'an exception of the body goes on';
is @log, ['close'], '... after the phaser ran';

@log = ();
try { react { whenever Supply.from-list(1) { die 'q' }; CLOSE { @log.push: 'close' } } }
is $!.message, 'q', 'an exception of a whenever block goes on';
is @log, ['close'], '... after the phaser ran';

sub f { react { whenever Supply.from-list(1) { return 7 }; CLOSE { @log.push: 'close' } } }
@log = ();
is f(), 7, 'a "return" leaves the block';
is @log, ['close'], '... and runs the phaser';

@log = ();
for ^2 -> $i { react { whenever Supply.from-list(1) { @log.push: $i }; CLOSE @log.push("c$i") } }
is @log, [0, 'c0', 1, 'c1'], 'each entry of the block runs its own';

@log = ();
react {
    CLOSE { @log.push: 'outer' }
    react { CLOSE { @log.push: 'inner' }; whenever Supply.from-list(1) { @log.push: $_ } }
}
is @log, [1, 'inner', 'outer'], 'nested blocks run theirs inside out';

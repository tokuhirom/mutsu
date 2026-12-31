use Test;

# What a statement call answers is sunk the same way however often the method
# that holds the statement has run: an unsuccessful `Proc` and an unhandled
# `Failure` throw, a user's `sink` runs, a plain value does nothing.

my class MyFailure is Failure { }
my $sinks = 0;
my class Sinker { method sink { $sinks++ } }
my class Plain { has $.v = 1 }

my $failed = run($*EXECUTABLE, '-e', 'exit 3');
my $ok = run($*EXECUTABLE, '-e', 'exit 0');

my class C {
    has @!log = 1, 2;
    method proc { $failed<> }
    method fine { $ok<> }
    method held-proc($p) { $p }
    method failure { Failure.new(X::AdHoc.new(payload => 'plain')) }
    method my-failure { MyFailure.new(X::AdHoc.new(payload => 'mine')) }
    method sinker { Sinker.new }
    method same($x) { $x }
    method lst { @!log }

    method drop-held-proc($p) { self.held-proc($p); 'after' }
    method drop-failure { self.failure; 'after' }
    method drop-my-failure { self.my-failure; 'after' }
    method drop-sinker { self.sinker; 'after' }
    method drop-same($x) { self.same($x); 'after' }
    method drop-list { self.lst; 'after' }
    method drop-two($x) { self.same($x); self.same($x); self }
    method drop-proc { self.proc; 'after' }
    method drop-fine { self.fine; 'after' }
}

my $c = C.new;
sub outcomes(&call) {
    my %seen;
    for ^400 { %seen{ (try { call() }) // $!.^name }++ }
    %seen
}

is-deeply outcomes({ $c.drop-failure }), %('X::AdHoc' => 400), 'an unhandled Failure throws every time';
is-deeply outcomes({ $c.drop-my-failure }), %('X::AdHoc' => 400), 'so does one of a subclass';

is-deeply outcomes({ $c.drop-proc }), %('X::Proc::Unsuccessful' => 400),
    'an unsuccessful Proc throws every time';
is-deeply outcomes({ $c.drop-held-proc($failed) }), %(after => 400), 'not one in a variable';
is-deeply outcomes({ $c.drop-fine }), %(after => 400), 'nor a successful one';

is-deeply outcomes({ $c.drop-sinker }), %(after => 400), 'an object with a sink method';
is $sinks, 400, '... has it run once a call';
$sinks = 0;
my $sinker = Sinker.new;
is-deeply outcomes({ $c.drop-same($sinker) }), %(after => 400), 'the same in a variable';
is $sinks, 0, '... is not sunk';

for 1, 'str', 2.5, 10 ** 30, Plain.new, [1, 2], {:a}, (1, 2), Any, Nil, True, (a => 1), 1..3 -> $v {
    is-deeply outcomes({ $c.drop-same($v) }), %(after => 400), "a sunk {$v.^name} does nothing";
}
is-deeply outcomes({ $c.drop-list }), %(after => 400), 'a sunk attribute does nothing';
my $all = 0;
for ^400 { $all++ if $c.drop-two($_) === $c }
is $all, 400, 'two sunk calls and self';

done-testing;

use Test;

# A method of a built-in class called on the type object exists: the error is
# about the invocant, not "No such method" (#24348).

plan 19;

sub message(&code) { try { my $r = code(); $r.sink }; $! ?? $!.message !! 'lived' }
sub first-line(&code) { message(&code).lines[0] }
sub words(&code) { message(&code).words.join(' ') }

sub needs-instance($method, $type) {
    "Invocant of method '$method' must be an object instance of type '$type', not a type object of type '$type'. Did you forget a '.new'?"
}
is words({ Lock.lock }), needs-instance('lock', 'Lock'), 'Lock.lock';
is words({ Channel.send(1) }), needs-instance('send', 'Channel'), 'Channel.send';
is words({ Promise.result }), needs-instance('result', 'Promise'), 'Promise.result';
is words({ Supplier.emit(1) }), needs-instance('emit', 'Supplier'), 'Supplier.emit';
is words({ IO::Path.child('a') }), needs-instance('child', 'IO::Path'), 'IO::Path.child';
throws-like { Pair.antipair }, X::Parameter::InvalidConcreteness, 'Pair.antipair';

sub no-attributes($type) {
    "Cannot look up attributes in a $type type object. Did you forget a '.new'?"
}
is message({ Cancellation.cancel }), no-attributes('Cancellation'), 'Cancellation.cancel';
is message({ Cancellation.cancelled }), no-attributes('Cancellation'), 'an accessor';
is message({ Channel.closed }), no-attributes('Channel'), 'Channel.closed';
is message({ Pair.key }), no-attributes('Pair'), 'Pair.key';
is message({ Tap.close }), no-attributes('Tap'), 'Tap.close';
is message({ Version.parts }), no-attributes('Version'), 'Version.parts';
is message({ Match.from }), no-attributes('Match'), 'Match.from';

is first-line({ Promise.keep }),
    'Cannot resolve caller keep(Promise:U: ); none of these signatures matches:', 'a multi';
like message({ Promise.keep }), /'(Promise:D $:: Mu \result, *%_)'/, 'with its candidates';
like message({ IO::Path.slurp }), /'(IO::Path:D $:: :$bin'/, 'the candidates of IO::Path.slurp';
is message({ Channel.send }),
    'Too few positionals passed; expected 2 arguments but got 1', 'the arguments come first';

my class Mine is Channel { }
like message({ Mine.send(1) }), /'type object of type' \s "'Mine'"/, 'a subclass';
throws-like { Channel.no-such }, X::Method::NotFound, 'a method nobody has';

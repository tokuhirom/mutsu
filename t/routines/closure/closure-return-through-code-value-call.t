use Test;

# A routine that calls a code value takes a light frame of its own
# (ADR-20479). A control exception the called code raises unwinds through it
# exactly as through a full call frame.

plan 13;

sub run-it(&c) { c(); 'fell through' }
sub caller-a { run-it({ return 'from caller-a' }); 'not reached' }
is caller-a(), 'from caller-a', "a closure's return passes the frame that called it";

my $after = 0;
sub mid(&c) { run-it(&c); $after = 1; 'mid' }
sub caller-b { mid({ return 'from caller-b' }); 'not reached' }
is caller-b(), 'from caller-b', 'and passes two such frames';
is $after, 0, 'no frame on the way resumes';

sub catches(&c) {
    try { c(); CATCH { default { return 'caught' } } }
    'not caught'
}
is catches({ die 'boom' }), 'caught', 'a CATCH that answers with return leaves its own routine';
is catches({ 1 }), 'not caught', 'nothing raised';

sub with-named(&c, :$twice) { $twice ?? c() + c() !! c() }
is with-named({ 21 }), 21, 'a plain & parameter next to a named';
is with-named({ 21 }, :twice), 42, 'with the named passed';
sub caller-c { with-named({ return 'from caller-c' }); 'not reached' }
is caller-c(), 'from caller-c', 'a return through a frame with a named parameter';

throws-like { with-named(5) }, X::TypeCheck::Binding::Parameter,
    'a & parameter still requires a Callable';

sub ret-int() returns Int { 3 }
sub ret-str() returns Str { 'pigs' }
multi sub by-return(Int &x) { 'int:' ~ x() }
multi sub by-return(Str &x) { 'str:' ~ x() }
is by-return(&ret-str), 'str:pigs', "a typed & parameter checks the routine's return type";
is by-return(&ret-int), 'int:3', 'the other candidate';

sub value-call($x) { my $code = $x; $code() + 1 }
is value-call({ 41 }), 42, 'a call on a value held in a scalar';
is (value-call({ $_ }) for 1..2).join(','), '2,3', 'repeated calls';

use Test;

# An `our sub` of a block and a `my sub` of the scope around it are two symbols:
# the one is the package's, the other is lexical (#26012).

plan 30;

sub plain($x) { "o$x" }
{
    our sub plain($x) { "b$x" }
    is plain(1), 'b1', 'the block sees its own';
}
is plain(1), 'o1', 'the code after the block sees the lexical one';
is &plain(1), 'o1', 'also as a code object';
is &OUR::plain(1), 'b1', '&OUR:: names the one of the package';
is OUR::<&plain>(1), 'b1', 'so does its stash';
is GLOBAL::plain(1), 'b1', 'and the qualified call';
is EVAL('plain(1) ~ &OUR::plain(1)'), 'o1b1', 'an EVAL sees both';
is (await start { plain(1) ~ &OUR::plain(1) }), 'o1b1', 'so does another thread';

class C {
    sub both($x) { "o$x" }
    { our sub both($x) { "b$x" } }
    method calls { both(1) ~ &OUR::both(1) ~ C::both(1) }
}
is C.calls, 'o1b1b1', 'in the methods of a class';
is C::both(2) ~ C::<&both>(2) ~ &C::both(2), 'b2b2b2', 'and from outside of it';

module M {
    sub both($x) { "o$x" }
    { our sub both($x) { "b$x" } }
    our sub calls { both(1) }
}
is M::calls(), 'o1', 'in the routines of a module';
is M::both(1), 'b1', 'the qualified call of a module';
is M::.keys.sort.join(' '), '&both &calls', 'the stash lists the one of the package';

sub in-sub($x) { "o$x" }
sub declares { our sub in-sub($x) { "b$x" } }
my $answer = declares();
is in-sub(1), 'o1', 'an our sub of a routine leaves the name alone';
is $answer(1) ~ &OUR::in-sub(1), 'b1b1', 'and is the one of the package';

sub repeated($x) { "o$x" }
for 1..2 { our sub repeated($x) { "b$x" }; is repeated(1), 'b1', 'in a loop' }
is repeated(1), 'o1', 'and after it';

sub recursive($x) { 'o' }
{ our sub recursive($x) { $x ?? recursive($x - 1) ~ 'b' !! 'e' } }
is recursive(2) ~ &OUR::recursive(2), 'oebb', 'a recursive one calls itself';

sub calls-next($x) { 'o' }
{
    my $z = 5;
    our sub calls-next($x) { beside() ~ $z }
    sub beside { 'b' }
    $z = 6;
}
is calls-next(1) ~ &OUR::calls-next(1), 'ob6', 'it keeps the routines and variables of its block';

multi sub several(Int $x) { "o$x" }
{ our sub several($x) { "b$x" } }
is several(1) ~ &OUR::several(1), 'o1b1', 'beside a multi';

my &variable = -> $x { "o$x" };
{ our sub variable($x) { "b$x" } }
is variable(1) ~ &OUR::variable(1), 'o1b1', 'beside a code variable';

sub with-proto($x) { "o$x" }
{ our proto with-proto($) {*}; multi sub with-proto(Int $x) { "b$x" } }
is with-proto(1) ~ &OUR::with-proto(1), 'o1b1', 'an our proto';

sub evalled($x) { "o$x" }
EVAL 'our sub evalled($x) { "b$x" }';
is evalled(1) ~ &OUR::evalled(1), 'o1b1', 'one of an EVAL';

{
    sub inner($x) { "o$x" }
    { our sub inner($x) { "b$x" } }
    is inner(1), 'o1', 'two blocks deep';
}
is &OUR::inner(1), 'b1', 'and after both';

# A routine or a closure means the routine of the scope it was written in.
# The first is a program of its own: it is about subs of the file itself.
my $beside = q:to/RAKU/;
    sub q1 { "o" }; sub g { q1() }; { our sub q1 { "b" }; print g(), q1() }; print g()
    RAKU
is run($*EXECUTABLE, '-e', $beside, :out).out.slurp(:close), 'obo',
    'a sub beside the block calls the sub beside it';

sub outer-called { "o" }
sub calls-it { outer-called() }
{
    our sub outer-called { "b" }
    is outer-called(), 'b', 'the block calls its own';
    our &kept = { outer-called() };
}
is &OUR::kept(), 'b', 'a closure of the block calls the our sub of the block';
is calls-it(), 'o', 'and the sub beside the block is as before';

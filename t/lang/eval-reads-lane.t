use Test;
use MONKEY-SEE-NO-EVAL;

# An `EVAL` of a source that only reads (ADR-23291 amendment 1). Every answer
# here is rakudo's; the lane and the full path must both give it.

plan 46;

my $x = 5;
my @a = 1, 2, 3;
my %h = a => 1, b => 2;
sub idn($v) { $v }

is EVAL('$x + 1'), 6, 'a scalar';
is EVAL('@a[1] + 1'), 3, 'an element';
is EVAL('%h<b>'), 2, 'a hash element';
is EVAL('[1, 2, $x].sum'), 8, 'a method on a list';
is EVAL('idn(3) + $x'), 8, 'a sub of the program';
is EVAL('"a$x"'), 'a5', 'an interpolation';
is EVAL('@a.elems'), 3, 'a method on an array';
EVAL('@a.push(4)');
is @a.elems, 4, 'a method that changes the caller\'s array';
is $x.EVAL, 5, '.EVAL';
is '$x + 2'.EVAL, 7, '.EVAL of a source';

# The caller's scope.
{
    my $x = 'inner';
    is EVAL('$x'), 'inner', 'the innermost variable of a block';
}
sub in-routine($p) { my $l = $p * 2; EVAL('$p + $l') }
is in-routine(3), 9, 'the parameters and variables of a routine';
is (1..3).map({ EVAL('$_ * 2') }).join(','), '2,4,6', 'the topic of a block';
class C {
    has $.v = 7;
    method read() { EVAL('$.v + 1') }
    method me() { EVAL('self.v') }
}
is C.new.read, 8, 'a public attribute of the invocant';
is C.new.me, 7, 'self';
sub closure() { my $n = 40; -> { EVAL('$n + 2') } }
is closure().(), 42, 'a variable a closure keeps';

# A caller's `my sub` is not in the scope of the sub that calls EVAL.
sub evals($s) { try EVAL($s) }
sub hides() {
    my sub local($v) { $v + 100 }
    my $seen = evals('local(1)');
    ($seen, EVAL('local(1)'), local(1))
}
my ($seen, $own, $after) = hides();
nok $seen.defined, 'the my sub of a dynamic caller is hidden';
is $own, 101, 'the my sub of the calling routine itself is not';
is $after, 101, 'and is still there afterwards';

# What a called routine sees of its callers.
sub frame-file() { callframe(1).file.Str }
like EVAL('frame-file()'), /EVAL_\d+/, 'callframe names the unit';
{
    my $*dyn = 11;
    sub reads-dyn($n) { $*dyn + $n }
    is EVAL('reads-dyn(1)'), 12, 'a dynamic variable through a called sub';
    is EVAL('$*dyn'), 11, 'and one the unit reads itself';
}

# Errors.
class X::Mine is Exception { method message() { 'mine' } }
sub throws($n) { X::Mine.new.throw }
{
    my $err;
    { EVAL('throws(1)'); CATCH { default { $err = $_ } } }
    isa-ok $err, X::Mine, 'an exception thrown by a called sub';
    is $err.message, 'mine', 'its message';
    ok $err.backtrace.list.grep({ (.file // '').contains('EVAL_') }).elems > 0,
        'its backtrace has the unit';
    ok $err.backtrace.list.grep({ (.subname // '') eq 'throws' }).elems > 0,
        'and the sub';
}
{
    my $calls = 0;
    sub counts-and-dies($n) { $calls++; die 'no' }
    try EVAL('counts-and-dies(1)');
    is $calls, 1, 'a unit that throws runs once';
}
throws-like { EVAL('$nope + 1') }, X::Undeclared, 'an undeclared variable';
throws-like { EVAL('nosuch(1)') }, X::Undeclared::Symbols, 'an undeclared routine';
throws-like { EVAL('$x +') }, X::Comp, 'a source that does not parse';
throws-like { EVAL('$x.nosuch') }, X::Method::NotFound, 'a missing method';
is (try EVAL('$x + 1')), 6, 'and the next one is unharmed';

# Things that run user code while the unit reads.
{
    my $reads = 0;
    my $p := Proxy.new(FETCH => method () { $reads++; 21 }, STORE => method ($v) { });
    is EVAL('$p * 2'), 42, 'a Proxy';
    ok $reads > 0, 'was fetched';
}
{
    sub infix:<plus>($l, $r) { "$l plus $r" }
    is EVAL('1 plus $x'), '1 plus 5', 'an operator the block declares';
}
{
    my sub shadow($v) { "inner $v" }
    is EVAL('shadow(1)'), 'inner 1', 'a my sub of the block';
}
sub nested($s) { EVAL($s) }
is EVAL('nested(\'$x + 3\')'), 8, 'an EVAL called by the unit (not in the lane)';
my $src = '$x + 3';
is EVAL('nested($src)'), 8, 'an EVAL called by a routine the unit calls';
is EVAL('nested($src) + $x'), 13, 'and the unit goes on in its own scope';

# What stays as it was.
{
    $_ = 'topic';
    EVAL('$x + 1');
    is $_, 'topic', 'the topic';
    'abc' ~~ /b/;
    EVAL('$x + 1');
    is $/.Str, 'b', 'the match';
}
sub soft($n) { fail 'soft' }
{
    use fatal;
    my $r = EVAL('soft(1).defined');
    is $r, False, 'the fatal of the caller is not the unit\'s';
}
sub declares($n) { EVAL('our sub made-by-eval() { 9 }'); EVAL('made-by-eval()') if False; $n }
is EVAL('declares(4)'), 4, 'a called sub whose own EVAL declares';
is EVAL('$x + 1') + EVAL('$x + 1'), 12, 'the same source twice';
is EVAL("\$x\n"), 5, 'a trailing newline';

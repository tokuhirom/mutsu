use Test;

# Defaults and `where` clauses of positional parameters, in the shapes a light
# call takes and the ones it must leave to the general binder. Every call is
# made several times from one site: the later ones take the cached path.
# See docs/adr/23784 D2.

sub each-call($what, &call, *@expected) {
    is (^3).map({ call() }).join(' '), @expected.elems == 1 ?? (@expected[0] xx 3).join(' ') !! @expected.join(' '), $what;
}
sub refused(&call) { (try call()) // 'refused' }

# --- defaults ---
my $counter = 10;
sub counts($x, $y = $counter++) { "$x-$y" }
each-call 'a default runs once per call', { counts(1) }, '1-10', '1-11', '1-12';
each-call 'and not for a passed argument', { counts(1, 5) }, '1-5';
is $counter, 13, 'the default wrote its outer variable';

sub chain($x, $y = $x, $z = $y + 1) { "$x$y$z" }
each-call 'a default reads earlier parameters', { chain(1) }, '112';
each-call 'one argument more', { chain(1, 2) }, '123';
each-call 'all arguments', { chain(1, 2, 9) }, '129';

sub block($x, $y = { $x + 1 }) { $y() }
each-call 'a block as the default', { block(4) }, '5';
sub code($x, &f = -> $v { $v * $x }) { f(3) }
each-call 'a code parameter with a default', { code(4) }, '12';
sub declares($x, $y = (my $z = $x * 2)) { "$y$z" }
each-call 'a default that declares a variable', { declares(4) }, '88';
sub statements($x, $y = do { my $r = 0; $r += $_ for ^4; $r }) { $y }
each-call 'a default with statements', { statements(1) }, '6';
sub fresh($x, $y = [$x]) { $y.push(3); $y.elems }
each-call 'a fresh array for each call', { fresh(1) }, '2';
sub sized($x, @y = [$x, 1]) { @y.elems }
each-call 'an array parameter', { sized(1) }, '2';
sub copied($x, $y is copy = $x + 1) { $y++; $y }
each-call 'an is copy parameter', { copied(1) }, '3';
sub coerced($x, Int(Str) $y = '42') { $y.^name ~ $y }
each-call 'a coercing type', { coerced(1) }, 'Int42';
sub native(int $x, int $y = $x + 1) { $y }
each-call 'native parameters', { native(3) }, '4';
sub returns($v) { return $v * 100 }
sub calls($x, $y = returns($x)) { $y }
each-call 'a default that calls a sub with a return', { calls(2) }, '200';
sub dynamic($x, $y = $*D) { $y }
{ my $*D = 'dyn'; each-call 'a dynamic variable', { dynamic(1) }, 'dyn'; }
sub assigned($x, $y = $x.succ) { $y = 3; CATCH { default { return .^name } } }
each-call 'the parameter stays readonly', { assigned(1) }, 'X::AdHoc';
sub recursive($n, $acc = $n * 2) { $n == 0 ?? $acc !! recursive($n - 1) + $acc }
each-call 'recursion', { recursive(5) }, '30';
sub topic($x, $y = $x + 1) { "$y$_" given 'T' }
is (1, 2).map({ topic($_) ~ $_ }).join(' '), '2T1 3T2', 'the topic of the caller and of the body';
sub named-too($x, $y = $x + 1, :$k = $y + 1) { "$y$k" }
each-call 'with a named parameter', { named-too(1) }, '23';
each-call 'with the named argument', { named-too(1, k => 2) }, '22';
sub fails-default($x, $y = fail('no')) { $y }
each-call 'a default that fails', { refused({ fails-default(1) }) }, 'refused';

# --- where ---
sub positive($x where * > 0) { $x }
each-call 'a where that holds', { positive(4) }, '4';
each-call 'a where that does not', { refused({ positive(-4) }) }, 'refused';
sub sees-earlier($x, $y where { $y > $x }) { "$x-$y" }
each-call 'a where that reads an earlier parameter', { sees-earlier(1, 2) }, '1-2';
each-call 'and refuses', { refused({ sees-earlier(3, 1) }) }, 'refused';
sub range($x where 1..5) { $x }
each-call 'a where that is a value', { range(3) ~ refused({ range(9) }) }, '3refused';
sub types($x where Int | Str) { $x }
each-call 'a where that is a junction', { types(1) ~ types('a') ~ refused({ types(1.5) }) }, '1arefused';
sub matches($x where /^ (\d) /) { $0.Str }
each-call 'a where that matches sets $/ for the body', { matches('5a') }, '5';
my $seen = 0;
sub writes($x where { $seen++; True }) { $seen }
each-call 'a where that writes an outer variable', { writes(1) }, 1, 2, 3;
sub optional($x, $y? where { !.defined || $_ > 0 }) { $y // 'none' }
each-call 'an optional parameter', { optional(1) ~ optional(1, 4) ~ refused({ optional(1, -4) }) }, 'none4refused';
sub both($a, $b = $a, $c where { $c == $b } = $b) { "$a$b$c" }
each-call 'defaults and a where', { both(1) ~ ' ' ~ both(1, 2) ~ ' ' ~ refused({ both(1, 2, 3) }) }, '111 122 refused';
sub slurps($x where { $_ > 0 }, *@r) { "$x-{@r.elems}" }
each-call 'before a slurpy', { slurps(1) ~ ' ' ~ slurps(1, 2, 3) }, '1-0 1-2';
sub updates($x is rw where * > 0, $y = $x + 1) { $x = $y }
my $rw = 1;
each-call 'an rw parameter', { updates($rw); $rw }, 2, 3, 4;
subset Pos of Int where * > 0;
sub subsetted(Pos $x, $y = $x + 1) { $y }
each-call 'a subset type', { subsetted(1) ~ refused({ subsetted(-1) }) }, '2refused';

# --- scopes ---
sub outer($n) {
    my sub inner($x, $y = $n + $x) { $y }
    my sub below($x where { $_ < $n }) { $x }
    inner(1) ~ below(1) ~ refused({ below(50) })
}
is outer(5) ~ ' ' ~ outer(6), '61refused 71refused', 'inner routines read the outer parameter';
class K {
    has $.v = 3;
    method default($x, $y = $!v + $x) { $y }
    method where($x where { $_ < $!v }) { $x }
    method calls($x, $y = self.default($x)) { $y }
}
my $k = K.new;
each-call 'methods', { $k.default(1) ~ $k.calls(2) ~ $k.where(1) ~ refused({ $k.where(9) }) }, '451refused';
my &closure = -> $x, $y = $x + 1 { $y };
each-call 'a pointy block', { closure(1) }, '2';
my &by-value = &chain;
each-call 'a sub in a variable', { by-value(1) ~ by-value(1, 2) }, '112123';
is (^3).map({ chain($_) }).join(','), '001,112,223', 'in a map';

# An expression names an earlier parameter without a sigil.
{
    sub term(\n, $k where { $k < n }) { "$k of {n}" }
    is term(5, 3), '3 of 5', 'a where clause reads a term parameter';
    dies-ok { term(2, 3) }, 'and rejects by it';
    sub code(&c, $x where { c($x) }, $y = c($x)) { "$x $y" }
    is code(* + 1, 2), '2 3', 'a where clause and a default call a code parameter';
    dies-ok { code({ $_ > 5 }, 2) }, 'and reject by it';
}

done-testing;

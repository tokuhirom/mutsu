use Test;

# A positional `@x = ...` / `%x = ...`: every call that omits the argument
# evaluates the default anew, a given argument binds the caller's container.

plan 71;

sub arr($x, @a = [1, 2]) { @a.push($x); @a }
is-deeply arr(3), [1, 2, 3], 'the default of an omitted @a';
is-deeply arr(4), [1, 2, 4], 'is a fresh Array per call';
nok arr(3) === arr(3), 'two calls have two containers';
is arr(3).^name, 'Array', 'and it is an Array';

sub hsh($x, %h = {}) { %h<k> = $x; %h }
is-deeply hsh(1), {k => 1}, 'the default of an omitted %h';
is-deeply hsh(2), {k => 2}, 'is a fresh Hash per call';
nok hsh(1) === hsh(1), 'two calls have two hashes';
sub filled($x, %h = {a => 1, b => $x}) { %h<c> = 3; %h }
is-deeply filled(7), {a => 1, b => 7, c => 3}, 'a filled Hash default';
is-deeply filled(8), {a => 1, b => 8, c => 3}, 'evaluated per call';

# A given argument.
my @g = 5, 6;
my %g = q => 1;
is-deeply arr(7, @g), [5, 6, 7], 'a given array binds';
is-deeply @g, [5, 6, 7], 'as the caller\'s container';
hsh(9, %g);
is-deeply %g, {q => 1, k => 9}, 'so does a given hash';
my $item = [8, 9];
is-deeply arr(1, $item), [8, 9, 1], 'an array in a scalar binds without its item';
is-deeply $item, $[8, 9, 1], 'and is shared too';
is arr(1, [2, 3]).elems, 3, 'an array literal';
sub total(@a = (1, 2)) { [+] @a }
is total(), 3, 'a List default';
is total((4, 5)), 9, 'a given List';
is total([4, 5, 6]), 15, 'a given Array';
is total(1..4), 10, 'a given Range';
is total((1, 2, 3).map(* + 1)), 9, 'a given Seq';
is total(()), 0, 'a given empty List';

# What the default is.
sub what(@a = (1, 2)) { @a.WHAT.^name }
is what(), 'List', 'a List default stays a List';
sub empty(@a = ()) { @a.^name ~ @a.elems }
is empty(), 'List0', 'an empty List';
sub frozen(@a = (1, 2)) { @a.push(3) }
dies-ok { frozen() }, 'which cannot grow';
sub seq(@a = (1, 2).map(* * 2)) { @a.join(',') ~ '/' ~ @a.join(',') }
is seq(), '2,4/2,4', 'a Seq default can be read twice';
sub range(@a = 1..3) { @a.^name ~ @a.elems }
is range(), 'Range3', 'a Range default';
sub deitem(@a = $[1, 2]) { @a.raku }
is deitem(), '[1, 2]', 'an itemized default loses its item';
sub deitemh(%h = ${a => 1}) { %h.raku }
is deitemh(), '{:a(1)}', 'also a Hash';
sub count(@a = $[1, 2]) { my $n = 0; $n++ for @a; $n }
is count(), 2, 'and iterates by element';

# Containers the default names are bound, not copied.
my @outer = 1, 2;
sub shares(@a = @outer) { @a.push(3); @a.elems }
is shares(), 3, 'an outer array as default';
is-deeply @outer, [1, 2, 3], 'is the array itself';
my %outer = a => 1;
sub sharesh(%h = %outer) { %h<b> = 2; %h.elems }
is sharesh(), 2, 'an outer hash as default';
is-deeply %outer, {a => 1, b => 2}, 'is the hash itself';
sub assigns(@a = [1, 2]) { @a = 7, 8, 9; @a }
is-deeply assigns(), [7, 8, 9], 'assignment to the default';
is-deeply assigns(), [7, 8, 9], 'again';
my @t = 1;
assigns(@t);
is-deeply @t, [7, 8, 9], 'assignment reaches a given array';

# Reading other parameters.
sub earlier($x, @a = [$x, $x + 1]) { @a.join(',') }
is earlier(4), '4,5', 'the default reads an earlier parameter';
is earlier(5), '5,6', 'of this call';
sub chain(@a = [1, 2], @b = [@a.elems, |@a]) { @b.join(',') }
is chain(), '2,1,2', 'a default reads an earlier default';
is chain([9]), '1,9', 'and an earlier argument';
is chain([9], [3]), '3', 'both given';
sub own(@a = @a) { @a.elems }
is own(), 0, 'a default that names its own parameter sees it empty';
sub ownh(%h = %h) { %h.elems }
is ownh(), 0, 'also a hash';
sub scalar-after(@a = [1], $n = @a.elems) { $n }
is scalar-after(), 1, 'a scalar default after an array one';
is scalar-after([1, 2, 3]), 3, 'with the array given';

# The body's reads by name.
sub byname(@a = [1, 2]) { EVAL '@a.elems' }
use MONKEY-SEE-NO-EVAL;
is byname(), 2, 'EVAL finds the default';
sub closes(@a = [1, 2]) { -> { @a[0] } }
is closes()(), 1, 'a closure keeps the default';
my &c1 = closes(); my &c2 = closes([5]);
is c1() ~ c2(), '15', 'of its own call';
sub nested(@a = [1, 2]) { my sub inner { @a.sum }; inner() }
is nested(), 3, 'a nested sub reads the default';
sub rec($n, @a = []) { @a.push($n); $n ?? rec($n - 1, @a) !! @a }
is-deeply rec(3), [3, 2, 1, 0], 'a recursion passes the default on';
is-deeply rec(2), [2, 1, 0], 'and starts over';

# Constraints and names.
sub untyped(@same = [1]) { @same.push('x'); @same.elems }
{
    my Int @same = 1, 2;
    is untyped(), 2, 'a typed variable of the caller does not constrain the default';
    dies-ok { untyped(@same) }, 'a given typed array keeps its type';
}
sub varname(@a = [1]) { @a.VAR.name }
is varname(), 'element', '.VAR.name of a default';
sub fail-arr(@a = 5) { @a }
throws-like { fail-arr() }, X::TypeCheck::Binding::Parameter, 'a default that is no Positional';
sub fail-hash(%h = 5) { %h }
throws-like { fail-hash() }, X::TypeCheck::Binding::Parameter, 'a default that is no Associative';
my $five = 5;
throws-like { total($five) }, X::TypeCheck::Binding::Parameter, 'a given Int';

# Side effects run once per omitting call, in order.
my @log;
sub note-it($v, $r) { @log.push($v); $r }
sub logged($x, @a = note-it('a', [1]), %h = note-it('h', {})) { @log.push('body') }
logged(1); logged(1, []); logged(1, [], {});
is @log.join(' '), 'a h body h body body', 'defaults run in order, only when omitted';
sub dying(@a = die('no default')) { 1 }
throws-like { dying() }, X::AdHoc, message => 'no default', 'a default that dies';
is dying([1]), 1, 'is not run for a given argument';

# Other callers: multi, slurpies, optional ones after, a code value.
multi m(Int $x, @a = [1, 2]) { "int@a.elems()" }
multi m(Str $x, %h = {a => 1}) { "str%h.elems()" }
is m(1), 'int2', 'a multi candidate';
is m('x'), 'str1', 'another candidate';
is m(1, [1]), 'int1', 'with the argument';
sub sl(@a = [1, 2], *@r) { @a.elems ~ '-' ~ @r.elems }
is sl(), '2-0', 'before a slurpy';
is sl([1], 2, 3), '1-2', 'with the arguments';
my &code = &total;
is code(), 3, 'through a code value';
is (^2).map({ arr($_).elems }).join(','), '3,3', 'from a loop body';
is sl(|()), '2-0', 'an empty slip omits it';
sub cp(@a is copy = [1, 2]) { @a.push(3); @a.elems }
is cp(), 3, 'is copy';
sub typed(Int @a = Array[Int].new(1, 2)) { @a.elems }
is typed(), 2, 'a typed parameter';
sub named(@a = [1, 2], :$n = 1) { @a.elems + $n }
is named(), 3, 'with a named parameter beside it';

use Test;
use MONKEY-SEE-NO-EVAL;

# A method's positional `@x = ...` / `%x = ...`: a call that omits the
# argument evaluates the default anew, a given one binds the caller's container.

plan 50;

my @file = 1, 2;
class C {
    has @.items = 1, 2;
    has $.n = 3;
    method arr($x, @a = [1, 2]) { @a.push($x); @a }
    method hsh($x, %h = {}) { %h<k> = $x; %h }
    method only(@a = [1, 2]) { @a.elems }
    method list(@a = (1, 2)) { @a.^name ~ @a.elems }
    method empty(@a = ()) { @a.^name ~ @a.elems }
    method seq(@a = (1, 2).map(* * 2)) { @a.join(',') ~ '/' ~ @a.join(',') }
    method deitem(@a = $[1, 2]) { @a.raku }
    method deitemh(%h = ${a => 1}) { %h.raku }
    method attr(@a = @!items) { @a.push(9); @a.elems }
    method acc(@a = self.items) { @a.elems }
    method acc2(@a = $.items) { @a.elems }
    method made(@a = [$!n, self.n + 1]) { @a.join(',') }
    method outer(@a = @file) { @a.push(3); @a.elems }
    method earlier($x, @a = [$x, $x + 1]) { @a.join(',') }
    method chain(@a = [1, 2], @b = [@a.elems, |@a]) { @b.join(',') }
    method after(@a = [1], $n = @a.elems) { $n }
    method assigns(@a = [1, 2]) { @a = 7, 8, 9; @a }
    method byname(@a = [1, 2]) { EVAL '@a.elems' }
    method closes(@a = [1, 2]) { -> { @a[0] } }
    method rec($n, @a = []) { @a.push($n); $n ?? self.rec($n - 1, @a) !! @a }
    method five(@a = 5) { @a }
    method fiveh(%h = 5) { %h }
    method dying(@a = die('no default')) { 1 }
    method named(@a = [1, 2], :$n = 1) { @a.elems + $n }
    method namedagg($x, :@a = [1, 2]) { @a.push($x); @a.elems }
    method cp(@a is copy = [1, 2]) { @a.push(3); @a.elems }
    method typed(Int @a = Array[Int].new(1, 2)) { @a.elems }
    method sl(@a = [1, 2], *@r) { @a.elems ~ '-' ~ @r.elems }
    multi method m(Int $x, @a = [1, 2]) { "int@a.elems()" }
    multi method m(Str $x, %h = {a => 1}) { "str%h.elems()" }
    method !priv(@a = [4, 5]) { @a.elems }
    method pub() { self!priv() + self!priv([1]) }
}
my $o = C.new;
sub twice(&c) { c() ~ '|' ~ c() }

is-deeply $o.arr(3), [1, 2, 3], 'the default of an omitted @a';
is-deeply $o.arr(4), [1, 2, 4], 'is a fresh Array per call';
nok $o.arr(3) === $o.arr(3), 'two calls have two containers';
is-deeply $o.hsh(1), {k => 1}, 'the default of an omitted %h';
is-deeply $o.hsh(2), {k => 2}, 'is a fresh Hash per call';
my @g = 5, 6;
my %g = q => 1;
is-deeply $o.arr(7, @g), [5, 6, 7], 'a given array binds';
is-deeply @g, [5, 6, 7], 'as the caller\'s container';
$o.hsh(9, %g);
is-deeply %g, {q => 1, k => 9}, 'so does a given hash';
my $item = [8, 9];
is-deeply $o.arr(1, $item), [8, 9, 1], 'an array in a scalar';
is-deeply $item, $[8, 9, 1], 'is shared too';
is twice({ $o.only }), '2|2', 'the only parameter omitted';
is $o.only((4, 5, 6)) ~ $o.only(1..4) ~ $o.only((1, 2, 3).map(* + 1)) ~ $o.only(()), '3430', 'a List, Range, Seq and empty List';
is twice({ $o.list }), 'List2|List2', 'a List default stays a List';
is twice({ $o.empty }), 'List0|List0', 'an empty List';
is twice({ $o.seq }), '2,4/2,4|2,4/2,4', 'a Seq default can be read twice';
is $o.deitem, '[1, 2]', 'an itemized default loses its item';
is $o.deitemh, '{:a(1)}', 'also a Hash';
is twice({ $o.attr }), '3|4', 'an attribute as default is the attribute itself';
is-deeply $o.items, [1, 2, 9, 9], 'as the object shows';
is twice({ $o.acc }) ~ $o.acc2, '4|44', 'through its accessor';
is twice({ $o.made }), '3,4|3,4', 'a default reads the object';
is C.new(n => 7).made, '7,8', 'of this call';
is twice({ $o.outer }), '3|4', 'a file variable as default is the variable itself';
is @file.elems, 4, 'as its owner sees';
is $o.earlier(4) ~ ' ' ~ $o.earlier(5), '4,5 5,6', 'the default reads an earlier parameter';
is twice({ $o.chain }), '2,1,2|2,1,2', 'a default reads an earlier default';
is $o.chain([9]) ~ ' ' ~ $o.chain([9], [3]), '1,9 3', 'and an earlier argument';
is $o.after ~ $o.after([1, 2, 3]), '13', 'a scalar default after an array one';
is-deeply $o.assigns, [7, 8, 9], 'assignment to the default';
my @t = 1;
$o.assigns(@t);
is-deeply @t, [7, 8, 9], 'assignment reaches a given array';
is $o.byname, 2, 'EVAL finds the default';
my &c1 = $o.closes; my &c2 = $o.closes([5]);
is c1() ~ c2(), '15', 'a closure keeps the array of its own call';
is-deeply $o.rec(3), [3, 2, 1, 0], 'a recursion passes the default on';
is-deeply $o.rec(2), [2, 1, 0], 'and starts over';
throws-like { $o.five }, X::TypeCheck::Binding::Parameter, 'a default that is no Positional';
throws-like { $o.fiveh }, X::TypeCheck::Binding::Parameter, 'a default that is no Associative';
my $five = 5;
throws-like { $o.only($five) }, X::TypeCheck::Binding::Parameter, 'a given Int';
throws-like { $o.dying }, X::AdHoc, message => 'no default', 'a default that dies';
is $o.dying([1]), 1, 'is not run for a given argument';
is $o.named ~ $o.named(:n(5)) ~ $o.named([1], :n(5)), '376', 'beside a named parameter';
is twice({ $o.namedagg(1) }), '3|3', 'a named array default is fresh too';
is twice({ $o.cp }), '3|3', 'is copy';
is twice({ $o.typed }), '2|2', 'a typed parameter';
is $o.sl ~ ' ' ~ $o.sl([1], 2, 3), '2-0 1-2', 'before a slurpy';
is $o.m(1) ~ $o.m('x') ~ $o.m(1, [1]), 'int2str1int1', 'multi candidates';
is twice({ $o.pub }), '3|3', 'a private method';
{
    my Int @a = 1, 2;
    is $o.arr('x').elems, 3, 'a typed variable of the caller does not constrain the default';
    dies-ok { $o.arr('x', @a) }, 'a given typed array keeps its type';
}
class D is C { method only(@a = [1, 2, 3]) { callsame() + @a.elems } }
is twice({ D.new.only }), '5|5', 'callsame omits it as the caller did';
is (^2).map({ $o.arr($_).elems }).join(','), '3,3', 'from a loop body';

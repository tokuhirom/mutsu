use Test;

# A method call that omits a parameter with a computed default runs the default
# in the method's frame before the body. Each call is made several times from
# one place, so that the later ones replay what the first one decided.

my $log = '';
sub note-it($what, $value) { $log ~= $what; $value }

class Base {
    has $!attr = 5;
    has $.w is rw = 6;
    has @.list = 1, 2;
    method set-attr($v) { $!attr = $v }
    method a($x, $y = $!attr) { "$x $y" }
    method acc($x, $y = $.w) { "$x $y" }
    method via-self($x, $y = self.w * 2) { "$x $y" }
    method earlier($x, $y = $x + 1, $z = $x + $y) { "$x $y $z" }
    method mixed($x, $y = $x + 1, $z = 9, $k?) { "$x $y $z {$k.defined}" }
    method order($x = note-it('a', 1), $y = note-it('b', 2), :$z = note-it('c', 3)) { "$x$y$z" }
    method named($x, :$y = $!attr, :$z = $y + 1) { "$x $y $z" }
    method typed($x, Int $y = $!attr) { "$x $y" }
    method named-typed($x, Int:D :$y = $!attr) { "$x $y" }
    method arr($x, @a = [1, 2]) { @a.push($x); @a.join(',') }
    method hash($x, %h = { a => 1 }) { %h<x> = $x; %h.sort.map({ .key ~ .value }).join(',') }
    method named-arr($x, :@a = [1, 2]) { @a.push($x); @a.join(',') }
    method attr-arr($x, @a = @!list) { "$x @a[]" }
    method code($x, &c = { $_ * 2 }) { c($x) }
    method code-earlier($x, &c = -> $n { $n + $x }) { c(10) }
    method named-code($x, :&c = { $_ * 3 }) { c($x) }
    method closure($x, $y = $x * 2) { my &f = { "$x $y" }; f() }
    method assigns($x, $y = $!attr) { my $z = $y; $z++; "$x $y $z" }
    method calls($x, $y = $!attr) { self.a($x, $y) ~ '!' }
    method early($x, $y = $!attr) { return 'none' unless $x; "got $y" }
    method returns-int($x, $y = $!attr --> Int) { $y }
    method recursive($n, $acc = self.zero) { $n == 0 ?? $acc !! self.recursive($n - 1, $acc + $n) }
    method nested($n, $rest = $n > 0 ?? self.nested($n - 1) !! 'end') { "$n $rest" }
    method zero { 0 }
    method topic($x, $y = $_) { $y.defined }
    method dies($x, $y = die('in the default')) { "$x $y" }
    method lives($x, $y = (try die 'x') // 'ok') { "$x $y" }
    method list-value($x, $y = (1, 2, 3)) { $y.elems }
    method where-self($x, $y = self.^name) { $y }
    method !priv($x, $y = $!attr) { "p $x $y" }
    method priv($x) { self!priv($x) }
    method dyn($x, $y = $*D) { "$x $y" }
    method ro($x, $y = $!attr) { $y = 3 }
    method state($x, $y = $!attr) { state $n = 0; $n++; "$n $y" }
}
class Derived is Base {
    method zero { 100 }
    method w { 60 }
    method early($x, $y = 'derived') { "D $y " ~ callsame }
}

sub each-time(&code, $times = 4) { join '|', (code() for ^$times) }

my $b = Base.new;
is each-time({ $b.a(1) }), (["1 5"] xx 4).join('|'), 'a private attribute';
$b.set-attr(7);
is each-time({ $b.a(1) }), (["1 7"] xx 4).join('|'), 'the attribute as it is at the call';
$b.set-attr(5);
is join(' ', ($b.a(1, $_ %% 2 ?? 8 !! $_) for ^4)), '1 8 1 1 1 8 1 3', 'given arguments';
is each-time({ $b.a(1) ~ $b.a(2, 3) }), (['1 52 3'] xx 4).join('|'), 'omitted and given in turn';
is each-time({ $b.acc(1) }), (['1 6'] xx 4).join('|'), 'an accessor';
is each-time({ $b.via-self(1) }), (['1 12'] xx 4).join('|'), 'a call on self';
is each-time({ $b.earlier(1) }), (['1 2 3'] xx 4).join('|'), 'earlier parameters';
is each-time({ $b.earlier(1, 5) }), (['1 5 6'] xx 4).join('|'), 'one of two given';
is each-time({ $b.mixed(1) }), (['1 2 9 False'] xx 4).join('|'), 'a constant default after a computed one';
is each-time({ $b.mixed(1, 2, 3, 4) }), (['1 2 3 True'] xx 4).join('|'), 'all given';
is each-time({ $b.order }), (['123'] xx 4).join('|'), 'three defaults with side effects';
is $log, 'abc' x 4, 'each ran once, in order';
$log = '';
is each-time({ $b.order(7, :z(9)) }), (['729'] xx 4).join('|'), 'only the omitted one';
is $log, 'b' x 4, 'only the omitted default ran';
is each-time({ $b.named(1) }), (['1 5 6'] xx 4).join('|'), 'named parameters';
is each-time({ $b.named(1, :y(2)) }), (['1 2 3'] xx 4).join('|'), 'a named one given';
is each-time({ $b.typed(1) }), (['1 5'] xx 4).join('|'), 'a typed parameter';
is each-time({ $b.named-typed(1) }), (['1 5'] xx 4).join('|'), 'a typed named parameter';
$b.set-attr('str');
for ^3 {
    throws-like { $b.typed(1) }, X::TypeCheck::Binding::Parameter, 'the default is type checked';
    throws-like { $b.named-typed(1) }, X::TypeCheck::Binding::Parameter, 'the named default is type checked';
}
$b.set-attr(5);
is each-time({ $b.arr(3) }), (['1,2,3'] xx 4).join('|'), 'an array of its own for each call';
my @given = 7;
is each-time({ $b.arr(3, @given) }), '7,3|7,3,3|7,3,3,3|7,3,3,3,3', "a given array is the caller's";
is each-time({ $b.hash(3) }), (['a1,x3'] xx 4).join('|'), 'a hash of its own for each call';
is each-time({ $b.named-arr(3) }), (['1,2,3'] xx 4).join('|'), 'a named array of its own for each call';
is each-time({ $b.attr-arr(3) }), (['3 1 2'] xx 4).join('|'), 'an array attribute';
is each-time({ $b.code(3) }), (['6'] xx 4).join('|'), 'a block';
is each-time({ $b.code(3, * + 1) }), (['4'] xx 4).join('|'), 'a given code object';
is join('|', ($b.code-earlier($_) for ^4)), '10|11|12|13', 'a block that reads an earlier parameter';
is each-time({ $b.named-code(3) }), (['9'] xx 4).join('|'), 'a named block';
is each-time({ $b.named-code(3, :c(* + 1)) }), (['4'] xx 4).join('|'), 'a given named code object';
for ^3 {
    throws-like { $b.code(3, 5) }, X::TypeCheck::Binding::Parameter, 'a number is no code object';
}
{
    my class Plain { method m($x, &c) { 1 } }
    for ^3 {
        throws-like { Plain.m(3, 5) }, X::TypeCheck::Binding::Parameter, 'nor for a parameter without a default';
    }
    is each-time({ Plain.m(3, Callable) ~ Plain.m(3, Plain.^lookup('m')) ~ Plain.m(3, &say) }),
        (['111'] xx 4).join('|'), 'every kind of code';
}
is join('|', ($b.closure($_) for ^4)), '0 0|1 2|2 4|3 6', 'a closure in the body sees both';
is each-time({ $b.assigns(1) }), (['1 5 6'] xx 4).join('|'), 'a copy in the body';
is $b.a(1), '1 5', 'the attribute is untouched';
is each-time({ $b.calls(1) }), (['1 5!'] xx 4).join('|'), 'a body that calls';
is each-time({ $b.early(0) ~ $b.early(1) }), (['nonegot 5'] xx 4).join('|'), 'an early return';
is each-time({ $b.returns-int(1) }), (['5'] xx 4).join('|'), 'a return type';
is each-time({ $b.recursive(4) }), (['10'] xx 4).join('|'), 'a recursive method';
is each-time({ $b.nested(3) }), (['3 2 1 0 end'] xx 4).join('|'), 'a default that calls the method itself';
is each-time({ $b.lives(1) }), (['1 ok'] xx 4).join('|'), 'a default with a try';
is each-time({ $b.list-value(1) }), (['3'] xx 4).join('|'), 'a list value';
is each-time({ $b.priv(1) }), (['p 1 5'] xx 4).join('|'), 'a private method';
for ^3 {
    throws-like { $b.dies(1) }, X::AdHoc, message => 'in the default', 'a default that dies';
}
is $b.a(1), '1 5', 'a call after one that died';
for 1, 2 -> $*D { is each-time({ $b.dyn(0) }), (["0 $*D"] xx 4).join('|'), 'a dynamic variable' }
for ^3 { dies-ok { $b.ro(1) }, 'the parameter is read-only' }
is each-time({ $b.state(1) }), '1 5|2 5|3 5|4 5', 'a state variable in the body';

my $d = Derived.new;
is each-time({ $d.recursive(4) }), (['110'] xx 4).join('|'), "a subclass's method in the default";
is each-time({ $d.acc(1) }), (['1 60'] xx 4).join('|'), "a subclass's accessor in the default";
is each-time({ $d.early(1) }), (['D derived got 5'] xx 4).join('|'), 'callsame with the arguments given';
is join('|', ($_.where-self(1) for $b, $d, $b, $d)), 'Base|Derived|Base|Derived', 'two classes at one call';

for ^3 { dies-ok { Base.a(1) }, 'a type object has no attribute to read' }
is each-time({ Base.where-self(1) }), (['Base'] xx 4).join('|'), 'a type object';

class Multi {
    has $!m = 3;
    multi method f(Int $x, $y = $!m) { "int $x $y" }
    multi method f(Str $x, $y = $x ~ '!') { "str $x $y" }
}
my $m = Multi.new;
is each-time({ $m.f(1) ~ $m.f('s') }), (['int 1 3str s s!'] xx 4).join('|'), 'multi methods';

role R { has $!r = 4; method rm($x, $y = $!r) { "$x $y" } }
class WithRole does R { }
is each-time({ WithRole.new.rm(1) }), (['1 4'] xx 4).join('|'), "a role's method";
class Holder { has $!bound; method hold(\c) { $!bound := c; self }; method get($x, $y = $!bound) { "$x $y" } }
my $source = 1;
my $holder = Holder.new.hold($source);
is join('|', (($source++, $holder.get(0))[1] for ^4)), '0 2|0 3|0 4|0 5', 'a bound attribute';
my $fetches = 0;
my $proxied = Holder.new.hold(Proxy.new(FETCH => { ++$fetches }, STORE => -> $, $ { }));
is $proxied.get(0) eq $proxied.get(0), False, 'an attribute bound to a Proxy is fetched';
my $mix = 5 but R;
is each-time({ $mix.rm(1) }), (['1 4'] xx 4).join('|'), 'a mixed-in method';

sub later-sees($who, $x) { $who.a($x) }
is join('|', (later-sees($_, 1) for $b, $d, $b)), '1 5|1 5|1 5', 'through a sub';

{
    use MONKEY-SEE-NO-EVAL;
    class Ev { method e($x, $y = EVAL('$x + 1')) { $y } }
    is each-time({ Ev.new.e(1) }), (['2'] xx 4).join('|'), 'EVAL in the default';
}

done-testing;

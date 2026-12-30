use Test;

# A method of a parametric role whose body cannot see the role's type
# parameters runs as a class's own method does; one that can see them must
# still find them. Each is called often enough to settle on its fast path.

plan 27;

role Mark { }
role Other { }
role Box[::T = Any, :$tag = 'none'] {
    has $.value;
    method five() { 5 }
    method mu(--> Mu) { Box }
    method yes(--> Bool) { True }
    method marked(--> Bool) { self ~~ Mark }
    method held() { $!value }
    method add($n) { $!value + $n }
    method apply(&f) { f($!value) }
    method type() { T }
    method is-t($v) { $v ~~ T }
    method typed(T $v) { "typed $v" }
    method tag() { $tag }
    method block() { (1, 2).map({ T.^name }).join(',') }
    method arr() { my T @a; @a.of }
    method role-name() { ::?ROLE.^name }
    method class-name() { ::?CLASS.^name }
    method store($v) { $!value = $v; self }
    method chain($n) { $n ?? self.chain($n - 1) !! self.type }
    method ev() { use MONKEY-SEE-NO-EVAL; EVAL 'T' }
    multi method mm(Int $x) { "int $x" }
    multi method mm(Str $x) { "str $x" }
}

class IntBox does Box[Int, :tag<i>] { }
class StrBox does Box[Str, :tag<s>] { }
class Both does Box[Int] { method five() { 'own' } }

sub often(&code) {
    my @seen;
    for ^300 { @seen.push(code()) }
    @seen.unique.elems == 1 ?? @seen[0] !! @seen.unique.raku
}

my $i = IntBox.new(value => 3);
my $s = StrBox.new(value => 'x');
my $m = (Box[Int].^pun but Mark).new(value => 7);

is often({ $i.five }), 5, 'a body with no names';
is often({ $m.five }), 5, 'on a pun with a role mixed in';
is often({ Both.new.five }), 'own', 'a class method wins';
ok often({ $i.mu.^name }) eq 'Box', 'naming its own role';
is often({ $i.yes }), True, 'a checked return';
is often({ $m.marked }), True, 'a smartmatch on the receiver';
is often({ $i.marked }), False, 'the same method elsewhere';
is often({ $m.held }), 7, 'an attribute';
is often({ $i.add(4) }), 7, 'a parameter';
is often({ $i.apply(* + 1) }), 4, 'a callback';

is often({ $i.type.^name }), 'Int', 'the type parameter';
is often({ $s.type.^name }), 'Str', 'the type parameter of another class';
is often({ $m.type.^name }), 'Int', 'the type parameter of a pun';
is often({ ($i.is-t(1), $i.is-t('a'), $s.is-t('a')).join(' ') }), 'True False True',
    'a smartmatch on the type parameter';
is often({ $i.typed(3) }), 'typed 3', 'a parameter typed by it';
dies-ok { $s.typed(3) }, 'and refused by it';
is often({ $i.tag ~ $s.tag }), 'is', 'a value parameter';
is often({ $i.block }), 'Int,Int', 'in a block';
is often({ $s.arr.^name }), 'Str', 'in a declaration';
is often({ $i.role-name.substr(0, 3) }), 'Box', '::?ROLE';
is often({ $i.class-name ~ $s.class-name }), 'IntBoxStrBox', '::?CLASS';
is often({ $i.store(3).held }), 3, 'a store';
is often({ $i.chain(3).^name ~ $s.chain(2).^name }), 'IntStr', 'through a recursion';
is often({ $i.mm(1) ~ $i.mm('a') }), 'int 1str a', 'a multi';
is often({ $i.ev.^name ~ $s.ev.^name }), 'IntStr', 'in an EVAL';

# Code that reads a caller's names, first compiled after the calls above.
role Peek[::T] {
    method look(&f) { f() }
    method plain() { 1 }
}
class PeekInt does Peek[Int] { }
my $p = PeekInt.new;
is often({ $p.look({ 2 }) }), 2, 'a method that calls a callback';
{
    use MONKEY-SEE-NO-EVAL;
    my &reader = EVAL q[use nqp; sub { my $x := nqp::getlexcaller('T'); nqp::isnull($x) ?? 'none' !! $x.^name }];
    is often({ $p.look(&reader) }), 'Int', 'then one that reads the names of its caller';
}

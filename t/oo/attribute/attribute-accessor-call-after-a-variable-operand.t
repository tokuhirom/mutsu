use Test;

# `$.x`, `@.x` and `%.x` are method calls on `self`: one that writes a variable
# is seen by the operands and arguments written before it.
plan 17;

my $w = 1;
class A {
    method m(:$a, :$b) { "$a|$b" }
    method p($a, $b)   { "$a|$b" }
}
my $o = A.new;
sub named(:$a, :$b) { "$a|$b" }
sub pos($a, $b) { "$a|$b" }

class S {
    has $.at is rw;
    method x()  { $w++; 'x' }
    method l()  { $w++; ('l',) }
    method h()  { $w++; %(:h) }
    method scalar()    { $o.m(a => $w, b => $.x) }
    method array()     { $o.m(a => $w, b => @.l) }
    method hash()      { $o.m(a => $w, b => %.h.elems) }
    method colon()     { $o.m(:a($w), :b($.x)) }
    method of-self()   { $o.m(a => $w, b => self.x) }
    method in-parens() { $o.m(a => $w, b => $.x()) }
    method sub-named() { named(a => $w, b => $.x) }
    method sub-pos()   { pos($w, $.x) }
    method meth-pos()  { $o.p($w, $.x) }
    method concat()    { $w ~ $.x }
    method list()      { my @a = $w, $.x; @a.join('|') }
    method store()     { $!at = $w; $.at = $.x; "$!at" }
    method own()       { my $v = 1; my &f = { $v++; 'f' }; $o.m(a => $v, b => f()) }
}
my $s = S.new;

# Each several times: the first call of a site takes another path.
sub rounds(&code) { (^4).map({ $w = 1; code() }).unique.join(' ') }

is rounds({ $s.scalar }),    '2|x', '$.x after a named argument';
is rounds({ $s.array }),     '2|l', '@.l';
is rounds({ $s.hash }),      '2|1', '%.h';
is rounds({ $s.colon }),     '2|x', ':b($.x)';
is rounds({ $s.of-self }),   '2|x', 'self.x';
is rounds({ $s.in-parens }), '2|x', '$.x()';
is rounds({ $s.sub-named }), '2|x', 'named arguments of a sub';
is rounds({ $s.sub-pos }),   '2|x', 'positional arguments of a sub';
is rounds({ $s.meth-pos }),  '2|x', 'and of a method';
is rounds({ $s.concat }),    '2x',  'an operator';
is rounds({ $s.list }),      '2|x', 'a list assigned to an array';
is rounds({ $s.store }),     'x',   'an attribute';
is rounds({ $s.own }),       '2|f', 'a variable of the method and a block';

{
    my class T {
        method y() { $w = 10; 1 }
        method add()  { $w + $.y }
        method less() { $w < $.y }
        method str()  { "$w $.y() $w" }
        method pair() { my %h = a => $w, b => $.y; %h<a> }
    }
    my $t = T.new;
    is rounds({ $t.add }), '11', 'addition';
    is rounds({ $t.less }), 'False', 'a comparison';
    is rounds({ $t.str }), '1 1 10', 'a string takes the value at once';
    is rounds({ $t.pair }), '10', 'a hash';
}

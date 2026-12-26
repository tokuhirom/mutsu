# `self.Parent::m($x, :$named)` and nested named aliases
# (`:deep(:deep-copy(:$clone))`): every call is made often enough to be
# replayed from its recorded resolution and call plan.
use Test;

plan 23;

class P {
    has $.x is rw;
    has @.log;
    method copy($from, Bool:D :deep(:deep-copy(:$clone)) = False) {
        $!x = $clone ?? "clone of $from" !! "plain $from";
        self
    }
    method named($a, :$b = 7, *%rest) { "$a/$b/{%rest.sort.map({ .key ~ '=' ~ .value }).join(',')}" }
    method required($a, :$need!) { "$a+$need" }
    method list(@a, :@more) { @a.push(1); @more.push(2) if @more.defined; @a.elems ~ '|' ~ @more.elems }
    method bump($n is rw) { $n++; $n }
    method typed(Int :$i) { $i.defined ?? "int $i" !! 'none' }
    method who(:$tag) { "P-{$tag // 'none'}" }
}
class C is P {
    method copy($from, Bool:D :deep(:deep-copy(:$clone)) = False) { self.P::copy($from, :$clone) }
    method two($a, $b) { self.P::named($a, :$b) }
    method extra($a) { self.P::named($a, :b(1), :zed(2), :c(3)) }
    method none($a) { self.P::named($a) }
    method miss($a) { self.P::required($a) }
    method need($a) { self.P::required($a, need => $a * 2) }
    method lists(@a, @b) { self.P::list(@a, more => @b) }
    method bumps() { my $v = 5; self.P::bump($v); $v }
    method spread(*@a, *%h) { self.P::named(|@a, |%h) }
    method typed-with($i) { self.P::typed(:$i) }
    method who(:$tag) { 'C>' ~ self.P::who(:$tag) }
}

my $c = C.new;
sub many(&code) { my %seen; %seen{code()}++ for ^300; %seen }

is-deeply many({ $c.copy('a', :clone).x }), %('clone of a' => 300), 'the innermost alias name';
is-deeply many({ $c.copy('a', :deep).x }), %('clone of a' => 300), 'the outer alias name';
is-deeply many({ $c.copy('a', :deep-copy).x }), %('clone of a' => 300), 'the middle alias name';
is-deeply many({ $c.copy('a', :!deep-copy).x }), %('plain a' => 300), 'a middle alias given False';
is-deeply many({ $c.copy('a').x }), %('plain a' => 300), 'the default of an omitted nested alias';
is-deeply many({ P.new.copy('b', :deep-copy).x }), %('clone of b' => 300), 'a plain call by the middle name';
throws-like { $c.copy('a', deep => 3) }, X::TypeCheck, 'the outer type still checks an argument';
throws-like { P.new.copy('a', clone => 3) }, X::TypeCheck, 'and one given by the inner name';

is-deeply many({ $c.two(1, 2) }), %('1/2/' => 300), 'a named argument through a qualified call';
is $c.two(1, 'str'), '1/str/', 'then with another type';
is-deeply many({ $c.extra(4) }), %('4/1/c=3,zed=2' => 300), 'the rest reaches the named slurpy';
is-deeply many({ $c.none(4) }), %('4/7/' => 300), 'the default of an omitted one';
is-deeply many({ $c.need(4) }), %('4+8' => 300), 'a required named argument';
throws-like { $c.miss(1) }, Exception, 'an omitted required one', message => /need/;
is-deeply many({ $c.spread(9, b => 8, k => 1) }), %('9/8/k=1' => 300), 'spread arguments';

my @a; my @b = 0;
$c.lists(@a, @b) for ^100;
is @a.elems, 100, 'an array argument is the caller\'s own';
is @b.elems, 101, 'and so is a named one';
is-deeply many({ $c.bumps }), %(6 => 300), 'an `is rw` parameter writes the caller\'s variable';

is-deeply many({ $c.typed-with(3) }), %('int 3' => 300), 'a typed named parameter';
throws-like { $c.typed-with('x') }, X::TypeCheck, 'refuses another type';
is-deeply many({ $c.who(:tag<t>) }), %('C>P-t' => 300), 'a same-named parent method';
is $c.who, 'C>P-none', 'with an undefined value';

P.^find_method('who').wrap(-> |c { '[' ~ callsame() ~ ']' });
is P.new.who(:tag<u>), '[P-u]', 'a later wrap is seen by a plain call';

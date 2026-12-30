use Test;

plan 47;

# The methods a built-in operation calls on an object of its own accord:
# `~$o` its `Str`, `+$o` its `Numeric`, `$o eq` its `Stringy` or `Str`.
sub each-time(&code) { (^4).map({ code() }).join('|') }

class S { has $.v is rw = 1; method Str { "s$!v" } }
my $s = S.new;
is each-time({ ~$s }), 's1|s1|s1|s1', 'prefix ~';
is each-time({ "<$s>" }), '<s1>|<s1>|<s1>|<s1>', 'interpolation';
is each-time({ $s ~ 'x' }), 's1x|s1x|s1x|s1x', 'infix ~';
is each-time({ $s eq 's1' }), 'True|True|True|True', 'eq';
is each-time({ ($s, $s).join('-') }), 's1-s1|s1-s1|s1-s1|s1-s1', 'join';
is each-time({ [$s, 2].Str }), 's1 2|s1 2|s1 2|s1 2', 'a list';
is each-time({ $s.v++; ~$s }), 's2|s3|s4|s5', 'the object as it is now';
is each-time({ my %h = $s => 1; %h.keys[0] }), 's5|s5|s5|s5', 'a hash key';
is each-time({ ($s x 2) }), 's5s5|s5s5|s5s5|s5s5', 'x';

class N { has $.v = 5; method Numeric { $!v } }
my $n = N.new;
is each-time({ +$n }), '5|5|5|5', 'prefix +';
is each-time({ $n + 1 }), '6|6|6|6', 'infix +';
is each-time({ 2 * $n }), '10|10|10|10', 'on the right';
is each-time({ $n + $n }), '10|10|10|10', 'both';
is each-time({ $n == 5 }), 'True|True|True|True', '==';
is each-time({ -$n }), '-5|-5|-5|-5', 'prefix -';
is each-time({ $n != 6 }), 'True|True|True|True', '!=';

# A subclass, a role and a parent answer for their own classes.
class S2 is S { }
class S3 is S { method Str { 'three' } }
role R { method Str { 'role' } }
class S4 does R { }
is (S.new, S2.new, S3.new, S4.new, S2.new).map({ ~$_ }).join('|'), 's1|s1|three|role|s1', 'classes in turn';
class C is S { method Str { '[' ~ callsame() ~ ']' } }
is each-time({ ~C.new }), '[s1]|[s1]|[s1]|[s1]', 'callsame in the method';
class D is S { method Str { '(' ~ self.S::Str ~ ')' } }
is each-time({ ~D.new }), '(s1)|(s1)|(s1)|(s1)', 'the method of the parent';
is each-time({ ~(S.new but role { method Str { 'mixed' } }) }), 'mixed|mixed|mixed|mixed', 'a mixin';

# What the method does shows.
my $count = 0;
class E { method Str { $count++; "e$count" } }
is each-time({ ~E.new }), 'e1|e2|e3|e4', 'a method that writes an outer variable';
is $count, 4, 'which has been called once each time';
sub local() { my $seen = 0; my class L { method Str { 'l' } }; for ^3 { $seen++ if ~L.new eq 'l' }; $seen }
is local(), 3, 'a class of a sub';
class Dies { method Str { die 'no text' }; method Numeric { die 'no number' } }
is each-time({ try { ~Dies.new }; $!.message }), (('no text') xx 4).join('|'), 'an exception of Str';
is each-time({ try { Dies.new + 1 }; $!.message }), (('no number') xx 4).join('|'), 'of Numeric';
is each-time({ try { "a{Dies.new}" }; $!.message }), (('no text') xx 4).join('|'), 'in an interpolation';
class Early { has $.v; method Str { return 'early' if $!v; 'late' } }
is (1, 0, 1).map({ ~Early.new(v => $_) }).join('|'), 'early|late|early', 'a method that returns';

# Multi methods, `where` clauses and accessors.
class M { has $.v; multi method Str(M:D: ) { "m$!v" }; multi method Str(M:U: ) { 'type' } }
is each-time({ ~M.new(v => 3) }), 'm3|m3|m3|m3', 'a multi method';
is each-time({ ~M }), 'type|type|type|type', 'and its candidate for the type';
class W { has $.v; multi method Str(W $ where { .v > 1 }: ) { 'big' }; multi method Str() { 'small' } }
is (1, 2, 1, 2).map({ ~W.new(v => $_) }).join('|'), 'small|big|small|big', 'a where clause on the invocant';
class A { has $.Str = 'attr'; has $.Numeric = 7 }
is each-time({ ~A.new }), 'attr|attr|attr|attr', 'an accessor';
is each-time({ A.new + 1 }), '8|8|8|8', 'an accessor for a number';
class Opt { method Str($a = 'dflt', :$b = 'n') { "$a$b" } }
is each-time({ ~Opt.new }), 'dfltn|dfltn|dfltn|dfltn', 'a method with optional parameters';
class F { method FALLBACK($name, |) { "f:$name" }; method Str { 'own' } }
is each-time({ ~F.new }), 'own|own|own|own', 'a class with FALLBACK';

# Changes made while the program runs.
class Late { method Str { 'before' } }
my $late = Late.new;
my @seen = (^3).map({ ~$late });
my $handle = Late.^lookup('Str').wrap(-> | { 'wrapped' });
@seen.push: ~$late;
Late.^lookup('Str').unwrap($handle);
@seen.push: ~$late;
is @seen.join('|'), 'before|before|before|wrapped|before', 'a method wrapped and unwrapped';
use MONKEY-TYPING;
class Aug { method Str { 'aug' } }
is each-time({ ~Aug.new }), 'aug|aug|aug|aug', 'before an augment';
class Aug2 is Aug { }
is each-time({ ~Aug2.new }), 'aug|aug|aug|aug', 'inherited';
Aug2.^add_method('Str', method { 'added' });
is each-time({ ~Aug2.new }), 'added|added|added|added', 'a method added later';
class G { method gist { 'g!' } }
is each-time({ G.new.gist ~ (G.new, 1).gist }), (('g!(g! 1)') xx 4).join('|'), 'the gist of a list';
class Sorted { has $.v; method Numeric { $!v }; method Str { "k$!v" } }
is (3, 1, 2).map({ Sorted.new(v => $_) }).sort(+*).map(~*).join(','), 'k1,k2,k3', 'sorting by the number';
is (^3).map({ Sorted.new(v => $_) }).sum, 3, 'sum';
class Boolish { has $.v; method Bool { $!v } }
is (True, False, True).map({ Boolish.new(v => $_) ?? 'y' !! 'n' }).join, 'yny', 'Bool';

# The body of a `proto method` runs, too.
class Pr {
    proto method Str(|) { '<' ~ {*} ~ '>' }
    multi method Str() { 'c' }
    proto method Bool(|) { !{*} }
    multi method Bool() { True }
    proto method Numeric(|) { 10 + {*} }
    multi method Numeric() { 1 }
}
is each-time({ ~Pr.new }), '<c>|<c>|<c>|<c>', 'prefix ~ and a proto with a body';
is each-time({ "a{Pr.new}" }), 'a<c>|a<c>|a<c>|a<c>', 'interpolation';
is each-time({ Pr.new ?? 1 !! 0 }), '0|0|0|0', 'a condition';
is each-time({ Pr.new + 1 }), '12|12|12|12', 'infix +';
is each-time({ (Pr.new, Pr.new)>>.Str.join }), '<c><c>|<c><c>|<c><c>|<c><c>', 'a hyper call';

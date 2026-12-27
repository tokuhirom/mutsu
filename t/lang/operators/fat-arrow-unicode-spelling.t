use Test;

# `⇒` (U+21D2) is another spelling of `=>`.

plan 26;

is (3 ⇒ 4).raku, '3 => 4', 'an infix';
is (a ⇒ 5).raku, ':a(5)', 'a bare word is quoted';
is (a⇒5).raku, ':a(5)', 'without spaces';
is (1 ⇒ 2 ⇒ 3).raku, '1 => 2 => 3', 'it groups to the right';
is (if ⇒ 1, q ⇒ 2, m ⇒ 3, s ⇒ 4, tr ⇒ 5).map(*.key).join(' '), 'if q m s tr',
    'keywords and quote words are quoted';
is (class ⇒ 1, my ⇒ 2, BEGIN ⇒ 3, do ⇒ 4, not ⇒ 5, x ⇒ 6).map(*.key).join(' '),
    'class my BEGIN do not x', 'declarators and operators are quoted';
is (True ⇒ 1, Int ⇒ 2, now ⇒ 3, pi ⇒ 4, self ⇒ 5).map(*.key).join(' '),
    'True Int now pi self', 'terms are quoted';

sub named(:$x) { $x }
is named(x ⇒ 3), 3, 'a named argument';
is (named x ⇒ 4), 4, 'a named argument of a listop call';
class A { has $.b }
is A.new(b ⇒ 7).b, 7, 'a named argument of a method';
class B { has $.b handles (up ⇒ 'uc') = 'q' }
is B.new.up, 'Q', 'in a handles trait';
enum E (one ⇒ 1, two ⇒ 2);
is two.value, 2, 'in an enum';

my %h = b ⇒ 2, c ⇒ 3;
is %h<c>, 3, 'in the list of a hash';
isa-ok {a ⇒ 1}, Hash, 'braces around a pair are a hash';
isa-ok {'a' ⇒ 1}, Block, 'a quoted key asks for => to make it a hash';
isa-ok { $_ ⇒ 1 }, Block, 'a pair of the topic is a block';
is %(a ⇒ 1).raku, '{:a(1)}', 'in a hash contextualizer';
is "{a ⇒ 5}$(b ⇒ 6)", "a\t5b\t6", 'in a string';

is &infix:<⇒>(1, 2).raku, '1 => 2', 'the routine';
is ([⇒] 1, 2, 3).raku, '1 => 2 => 3', 'a reduction';
is ((1, 2) Z⇒ (3, 4)).raku, '(1 => 3, 2 => 4).Seq', 'under Z';
is (<a b> X⇒ 1).raku, '(:a(1), :b(1)).Seq', 'under X';
is ((1, 2) >>⇒>> (3, 4)).raku, '(1 => 3, 2 => 4)', 'as a hyper';
is (1 R⇒ 2).raku, '2 => 1', 'under R';

throws-like 'say 3 ⇒', Exception, message => /'Missing required term after infix'/;
throws-like '(⇒ 3)', X::Syntax::InfixInTermPosition, infix => '⇒';

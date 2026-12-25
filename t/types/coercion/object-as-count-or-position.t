use v6;
use Test;

# A built-in that takes a count or a position reads an object given there with
# the object's own coercion methods (#24272).

plan 42;

class N {
    has $.v = 1;
    has @.calls;
    method Int { @!calls.push('Int'); $!v }
    method Real { @!calls.push('Real'); $!v }
    method Numeric { @!calls.push('Numeric'); $!v }
}
my $one = N.new;
my $two = N.new(v => 2);

is "abcd".substr($one), 'bcd', '.substr reads its start';
is-deeply $one.calls, ['Int'], '... with one call of .Int';
is "abcd".substr($one, $two), 'bc', '... and its length';
is substr("abcd", 0, $two), 'ab', 'substr does as a routine';
is "abc".chop($two), 'a', '.chop';
is chop("abc", $two), 'a', 'chop as a routine';
is "abc".indent($two), '  abc', '.indent';
is-deeply (1..5).skip($two), (3, 4, 5).Seq, '.skip';
is-deeply (1..5).head($two), (1, 2).Seq, '.head of a Range';
is-deeply (1, 2, 3).head($two), (1, 2).Seq, '.head of a List';
is-deeply [1, 2, 3].head($two), (1, 2).Seq, '.head of an Array';
is-deeply (1, 2, 3).combinations($two).elems, 3, '.combinations';
is-deeply (1, 1, 1).roll($two), (1, 1).Seq, '.roll';
is-deeply (1..5).rotor($two), ((1, 2), (3, 4)).Seq, '.rotor';
is-deeply (1..5).rotor($one => $one).elems, 3, '.rotor with a gap';
is-deeply "a b c".words($two), ('a', 'b').Seq, '.words';
is-deeply "a\nb\nc".lines($two), ('a', 'b').Seq, '.lines';
is-deeply "abcd".comb(1, $two), ('a', 'b').Seq, 'the limit of .comb';
is-deeply "a,b,c".split(',', $two), ('a', 'b,c').Seq, 'the limit of .split';
is 3.7.round($one), 4, '.round';
is-deeply 7.polymod($two, $two), (1, 1, 1).Seq, '.polymod';
is-deeply (1, 2, 3).AT-POS($one), 2, '.AT-POS';
{
    my @a = 1, 2, 3;
    @a.ASSIGN-POS($one, 9);
    is-deeply @a, [1, 9, 3], '.ASSIGN-POS';
}

class Endless { method Real { Inf }; method Numeric { Inf } }
is-deeply (1, 2, 3).head(Endless.new), (1, 2, 3).Seq, 'an infinite count takes all';

class IsInt is Int { }
is-deeply (1, 2, 3).head(IsInt.new(2)), (1, 2).Seq, 'an instance of a subclass of Int';
is-deeply (1, 2, 3).head(Duration.new(2)), (1, 2).Seq, 'a Duration';

throws-like { "abc".substr(class { }.new) }, X::Multi::NoMatch, 'no .Int to call';
throws-like { "abcd".index('c', $one) }, X::Multi::NoMatch, '.index takes a Cool only';
throws-like { "abcd".comb($one) }, X::Multi::NoMatch, '.comb has no object to match';
throws-like { (1, 2, 3).rotate($one) }, X::TypeCheck::Binding::Parameter, '.rotate takes a Cool only';

{
    my @a = 1, 2, 3;
    is-deeply @a[$one, 0], (2, 1), 'an object in a slice';
    is-deeply (1..5)[$one], 2, 'a subscript of a Range';
    @a[$one] = 9;
    is-deeply @a, [1, 9, 3], 'a store';
    @a[$one]++;
    is-deeply @a, [1, 10, 3], '... and an increment';
    ok @a[$one]:exists, ':exists';
    is-deeply @a[$one]:delete, 10, ':delete';
    my @b = [1, 2], [3, 4];
    @b[$one; $one] = 9;
    is-deeply @b, [[1, 2], [3, 9]], 'a store with two dimensions';
}

{
    my $s = "abcd";
    $s.substr-rw($one, $two) = "X";
    is $s, 'aXd', 'a store into .substr-rw';
    my $r := $s.substr-rw($one, $one);
    $r = "YY";
    is $s, 'aYYd', '... and through a variable bound to it';
    $s.substr-rw("1", "2") = "Z";
    is $s, 'aZd', '... at a position in a string';
}

{
    my class Key { method Int { 0 } }
    my multi postcircumfix:<[ ]>(@a, Key $k) { "own" }
    my multi postcircumfix:<{ }>(%h, Key $k) { "own" }
    my @a = 1, 2;
    my %h = a => 1;
    is @a[Key.new], 'own', 'a user candidate of [ ] gets the object';
    is %h{Key.new}, 'own', '... and one of { }';
}

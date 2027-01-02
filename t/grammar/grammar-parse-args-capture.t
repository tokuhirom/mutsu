use Test;

# `.parse(:args(...))` hands the start rule what the value's `.Capture` holds.

plan 21;

grammar G {
    token TOP($x = 1, :$k = 0) { \w { make "$x.raku() $k" } }
    token bare { \w }
}
sub given-args($args) { G.parse('a', :$args).made }

my $none = \();
my $both = \(2, :k(5));
my %held = args => $none;
my $held = %held<args>;
my $undefined;

is G.parse('a', :rule<bare>, :args($none)), 'a', 'an empty capture in a variable';
is G.parse('a', :rule<bare>, :args(%held<args>)), 'a', 'an empty capture in a hash';
is G.subparse('a', :rule<bare>, :args($undefined // $held)), 'a', 'an empty capture behind a //';
is G.parse('a', :args($both)).made, '2 5', 'a capture in a variable: both kinds of arguments';
is given-args($both), '2 5', 'a capture in a parameter';
is given-args(\(2, :k(5))), '2 5', 'a capture literal';
is given-args([4, 'k' => 3]), '4 3', 'an array';
is given-args((4,)), '4 0', 'a list';
my @array = 7,;
is G.parse('a', :args(@array)).made, '7 0', 'an array variable';
my %hash = k => 3;
is G.parse('a', :args(%hash)).made, '1 3', 'a hash gives named arguments';
is given-args(%hash), '1 3', 'a hash in a scalar';
is given-args((1..3).map(* + 1).head(1)), '2 0', 'a Seq';

is given-args(Nil), '1 0', 'Nil gives none';
is given-args(Any), '1 0', 'a type object gives none';
is given-args(()), '1 0', 'an empty list gives none';
is given-args(Empty), '1 0', 'Empty gives none';
is given-args(0), '1 0', 'a false value gives none';
is given-args((:k(7))), '1 0', 'a lone Pair names key and value, which the rule does not take';
is given-args(1..2), '1 0', 'nor what a Range has';
throws-like { given-args(4) }, X::Cannot::Capture, 'a number is no list of arguments';
throws-like { given-args('q') }, X::Cannot::Capture, 'nor is a string';

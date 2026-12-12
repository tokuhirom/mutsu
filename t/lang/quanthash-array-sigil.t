use Test;

plan 11;

my @counts is BagHash;
@counts<a>++;
is @counts.^name, 'BagHash', 'an array sigil can declare a BagHash container';
is @counts<a>, 1, 'associative updates use the declared local container';
my @initialized is BagHash = <a a b>;
is @initialized<a>, 2, 'the declaration initializes the selected container';
my $previous := @initialized;
@initialized = <b b>;
is $previous<b>, 2, 'whole assignment mutates the declared container in place';
sub replace-counts($value) { @initialized := $value }
my $replacement = BagHash.new(<c c>);
replace-counts($replacement);
is @initialized<c>, 2, 'a captured lexical rebinds to another declared container';
throws-like { @initialized := <d e> }, X::TypeCheck::Binding,
    expected => BagHash, 'a lexical rebind still requires its declared container type';
is $previous<b>, 2, 'a rebind leaves the original container alone';

my @typed is BagHash[Int] = (1, 2);
throws-like { @typed = 'wrong' }, X::TypeCheck,
    'whole assignment checks the declared key type';
is @typed{1}, 1, 'a failed store leaves the previous entries intact';
throws-like { @typed := BagHash.new('wrong') }, X::TypeCheck::Binding,
    'rebinding checks the key parameter together with the container type';
@typed := BagHash[Int].new(3, 3);
is @typed{3}, 2, 'a container of the same parameterized type can bind';

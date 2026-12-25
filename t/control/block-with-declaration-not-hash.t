use v6;
use Test;

plan 21;

# Braces that declare a variable are a block, whatever they look like.
is { $++ => $-- }.^name, 'Block', 'a pair of anonymous counters';
is { a => $++ }.^name, 'Block', 'a counter as the value';
is { a => 1, b => $++ }.^name, 'Block', 'a counter in a later pair';
is { a => ++$ }.^name, 'Block', 'a prefix increment';
is { a => (my $x = 1) }.^name, 'Block', 'my';
is { a => my $ = 1 }.^name, 'Block', 'an anonymous my';
is { (my $x = 1) => 2 }.^name, 'Block', 'my in the key';
is { a => (our $block-with-our = 1) }.^name, 'Block', 'our';
is { a => (state $x = 1) }.^name, 'Block', 'state';
is { a => (constant $x = 1) }.^name, 'Block', 'constant';
is { a => (enum <Block-A Block-B>) }.^name, 'Block', 'enum';
my %h = a => 1;
is { %h, b => $++ }.^name, 'Block', 'after a hash';

is-deeply (^3).map({ $++ => $-- }).List, (0 => 0, 1 => -1, 2 => -2), 'map calls it';
is-deeply (^2).map({ n => (my $x = $_) }).List, ((n => 0), (n => 1)), 'map with a my';

# What a nested block declares is its own.
is { a => do { my $x = 1 } }.^name, 'Hash', 'my in a do block';
is { a => { $++ } }.^name, 'Hash', 'a counter in a nested block';
is { a => "{$++}" }.^name, 'Hash', 'a counter in an interpolated block';
is { a => -> $x { $x } }.^name, 'Hash', 'a pointy block';
is { a => (class {}) }.^name, 'Hash', 'an anonymous class';
is { my => 1, state => 2, enum => 3 }.^name, 'Hash', 'declarators as keys';
is { a => 'my $x', b => <my x>, c => /a $ / }.^name, 'Hash', 'in quotes and regexes';

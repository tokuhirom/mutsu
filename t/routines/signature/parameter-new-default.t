use v6;
use Test;

# `Parameter.new(:default)` makes the parameter optional and shows the default
# (#25256).

plan 5;

my $p = Parameter.new(name => '$x', default => 3);
is $p.raku, '$x = 3', 'the default is shown';
ok $p.optional, 'the parameter is optional';
is $p.default.(), 3, 'the default is code';
is Parameter.new(type => Int, name => '$x', default => 3).raku, 'Int $x = 3', 'with a type';
is Signature.new(params => (Parameter.new(name => '$x', default => 'a'),)).raku,
    ':(Any $x = "a")', 'in a signature';

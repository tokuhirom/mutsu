use Test;

# `has ($.a!, $.b?)`: a list of attributes is a signature.

plan 7;

class Marked { has ($.n!, $.rest?) }
throws-like { Marked.new }, X::Attribute::Required, 'a `!` makes the attribute required';
is Marked.new(n => 1).n, 1, 'and it takes its value';
nok Marked.new(n => 1).rest.defined, 'a `?` changes nothing';

class Written { has ($.n!) is rw }
my $written = Written.new(n => 1);
$written.n = 2;
is $written.n, 2, 'a trait of the list applies';

class Apart { has ($.a; $.b) }
is Apart.new(a => 1, b => 2).b, 2, 'a semicolon separates too';

class Private { has ($!n!) }
throws-like { Private.new }, X::Attribute::Required, 'a private attribute can be required';
throws-like 'class Alone { has $.n! }', Exception, 'an attribute of its own takes no mark';

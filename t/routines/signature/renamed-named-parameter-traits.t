use Test;

# A trait on a renamed named parameter (`:from($lang) is copy`) is the new
# name's; a part of a destructured parameter has only its own.

plan 9;

multi kind($a is rw) { 'rw' }
multi kind($a is readonly) { 'ro' }

sub plain(:from($x)) { kind($x) }
sub copied(:from($x) is copy) { $x ~= '!'; kind($x) ~ $x }
sub twice(:one(:two($x)) is copy) { kind($x) }
is plain(:from<a>), 'ro', 'a renamed parameter is read-only';
is copied(:from<a>), 'rwa!', 'an `is copy` one is writable' for ^2;
is twice(:one<a>), 'rw', 'also with two names';
is twice(:two<a>), 'rw', 'by either of them';

my &block = -> :from($x) is copy { $x ~= '?'; $x };
is block(:from<b>), 'b?', 'a block' for ^2;

sub part(($x, $y)) { kind($x) }
is part((1, 2)), 'ro', 'a part is read-only';
sub own(($x is copy, $y)) { $x++; kind($x) ~ $x }
is own((1, 2)), 'rw2', 'a part with its own trait is not';

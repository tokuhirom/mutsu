use v6;
use Test;

# `.head`, `.tail` and `.first` of a slice answer the container of an element,
# and a call that answers an Array or a Hash is assigned as a whole (#24772).

plan 12;

sub t(&code, $expected, $name) { my @a = 1 .. 5; code(@a); is-deeply @a, $expected, $name }

t -> @a { @a[1 .. 2].head = 7 }, [1, 7, 3, 4, 5], '.head';
t -> @a { @a[1 .. 2].tail = 7 }, [1, 2, 7, 4, 5], '.tail';
t -> @a { @a[1, 2].first = 7 }, [1, 7, 3, 4, 5], '.first';
t -> @a { @a[1 .. 2].first(* > 2) = 7 }, [1, 2, 7, 4, 5], '.first with a matcher';
t -> @a { @a[1 .. *].head = 7 }, [1, 7, 3, 4, 5], 'an endless slice';
t -> @a { @a.push(6) = 1, 2 }, [1, 2], '.push';
t -> @a { @a.unshift(0) = 7, 8 }, [7, 8], '.unshift';
t -> @a { @a.splice(2) = 9 }, [1, 2], '.splice answers a new Array';
t -> @a { @a.clone = 1, 2 }, [1, 2, 3, 4, 5], 'and so does .clone';

my $r = [1 .. 5];
$r[1 .. 2].head = 7;
is-deeply $r, $[1, 7, 3, 4, 5], 'a slice of an Array in a scalar';
my %h = k => [1, 2, 3];
%h<k>[1 .. 2].tail = 7;
is-deeply %h, {k => [1, 2, 7]}, 'of one in a hash';
%h.push((b => 2)) = (c => 3);
is-deeply %h, {c => 3}, 'Hash.push';

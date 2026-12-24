use Test;

# A range between members counts with their values; its ends stay members.

plan 22;

enum Day <Sun Mon Tue>;

is-deeply (Sun..Mon).list, (0, 1), '.list has the values';
is (Sun..Tue).elems, 3, '.elems';
is-deeply (Sun..^Tue).list, (0, 1), 'an excluded end';
is-deeply (Sun^..Tue).list, (1, 2), 'an excluded start';
is (Sun..Tue).raku, 'Day::Sun..Day::Tue', '.raku keeps the members';
is (Sun..Tue).min, Sun, '.min is the member';
is-deeply (Mon..3).list, (1, 2, 3), 'a member and a number';
is-deeply (0..Mon).list, (0, 1), 'a number and a member';
is-deeply (Sun..Tue)[1], 1, 'an element';
is-deeply [Sun..Tue], [0, 1, 2], 'in an array';
is-deeply (Sun..Tue).reverse.List, (2, 1, 0), '.reverse';
is (Sun..Tue).sum, 3, '.sum';
is-deeply (Sun .. Inf)[^3].List, (0, 1, 2), 'without an end';
is-deeply <a b c d>[Mon..Tue], ('b', 'c'), 'as a subscript';
is-deeply (Sun..Tue).int-bounds, (0, 2), '.int-bounds';
my @seen;
@seen.push($_) for Sun..Tue;
is-deeply @seen, [0, 1, 2], 'in a loop';
is-deeply (Sun...Tue).List, (Sun, Mon, Tue), 'a sequence has the members';
is-deeply (Tue ...^ Sun).List, (Tue, Mon), 'downwards, without the end';
is-deeply (Sun ... 2).List, (Sun, Mon, Tue), 'to a number';
is-deeply (Mon ... *)[^3].List, (Mon, Tue, Tue), 'without an end it stays at the last member';
enum Letter (ex => 'x', wy => 'y', ze => 'z');
is-deeply (ex ... ze).List, (ex, 'y', 'z'), 'a member that is a string';
enum Switch (Off => False, On => True);
is-deeply (Off..On).list, (0, 1), 'members that are Bools';

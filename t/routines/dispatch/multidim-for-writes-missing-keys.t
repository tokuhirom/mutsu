use Test;

# `for %h{"a";"b";<c x>} { $_ = 9 }` writes the selected entries, the ones that do
# not exist yet included, and only reading them creates nothing (#23567).

plan 6;

my %h = a => { b => { c => 1, d => 2 } };
is-deeply %h{"a";"b";<c x>}.map({ .defined }).List, (True, False), 'a missing entry reads as undefined';
is-deeply %h, %(a => { b => { c => 1, d => 2 } }), '... and is not created';
for %h{"a";"b";<c x>} { $_ = 9 }
is-deeply %h, %(a => { b => { c => 9, d => 2, x => 9 } }), 'the missing entry is written';

for %h{"a";"z";<c x>} { }
is-deeply %h<a>.keys.List, ('b',), 'a loop that does not write creates no level';
for %h{"a";"z";<c x>} { $_ = 5 }
is-deeply %h<a><z>, { c => 5, x => 5 }, 'the missing level is made by the write';
is-deeply %h<a><b>, { c => 9, d => 2, x => 9 }, '... beside the old one';

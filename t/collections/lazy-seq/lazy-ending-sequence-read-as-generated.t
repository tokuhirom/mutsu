use v6;
use Test;

# `1, { $_ + 2 } ... 8` misses its end value and never ends, so nothing may
# run it further than a reader asks (#24400).
plan 33;

sub open-ended { (1, { $_ + 2 } ... 8) }

is open-ended().map(* + 1)[2], 6, '.map';
is open-ended().grep(* > 2).first, 3, '.grep';
is open-ended().skip(1).head, 3, '.skip';
is-deeply open-ended().kv[^4], (0, 1, 1, 3), '.kv';
is-deeply open-ended().pairs[1], (1 => 3), '.pairs';
is-deeply open-ended().rotor(2).head, (1, 3), '.rotor';
is-deeply open-ended().batch(2)[1], (5, 7), '.batch';
is open-ended().unique[1], 3, '.unique';
is open-ended().produce(&[+])[2], 9, '.produce';
is open-ended().flat[2], 5, '.flat';
is-deeply (open-ended() X (4, 5))[3], (3, 5), 'X';
is-deeply ((4, 5) X open-ended())[2], (4, 5), 'X, on the right';
is (open-ended() X+ (4, 5))[3], 8, 'X+';
is-deeply cross(open-ended(), (4, 5))[3], (3, 5), 'cross';
is-deeply roundrobin(open-ended(), (4, 5))[1], (3, 5), 'roundrobin';
is (|open-ended(), 4)[1], 3, 'a slip of it';
is flat(1, open-ended())[2], 3, 'flat beside another argument';
is flat(1, gather { take 1; loop { take 2 } })[2], 2, 'flat beside a gather without an end';

{
    my $calls = 0;
    my $s := (1, { $calls++; $_ + 2 } ... 9).map(* + 1);
    is $s[1], 4, 'an element of a .map';
    is $calls, 1, '... runs the closure as far as that';
}
{
    my $s = (1, { $_ + 2 } ... 9);
    is $s.map(* + 1).join(','), '2,4,6,8,10', 'one that meets its end';
    throws-like { $s.join }, X::Seq::Consumed, '... is a Seq, read once';
}

# An ending sequence is all there, however it is read.
is-deeply (0, |(1, { $_ + 2 } ... 5)), (0, 1, 3, 5), 'slipped into a list';
is-deeply [0, |(1, { $_ + 2 } ... 5)], [0, 1, 3, 5], 'slipped into an array';
is (sub (*@a) { @a.elems })(|(1, { $_ + 2 } ... 5)), 3, 'slipped into a call';
is-deeply ((1, { $_ + 2 } ... 5) »+» 1).List, (2, 4, 6), 'under a hyper operator';
is (1, { $_ + 2 } ... 5) cmp (1, 3, 5), Same, 'under cmp';
is "{(1, { $_ + 2 } ... 5)}", '1 3 5', 'in a string';

# A long built-in sequence was cut at 10,001 elements in some places.
is (0, |(1 ... 20000)).elems, 20001, 'a long sequence slipped into a list';
is ([+] |(1 ... 20000)), 200010000, '... and reduced';
is "{(1 ... 12000)}".chars, 60893, '... and in a string';
is ((1 ... 20000) »+» 1)[19999], 20001, '... and under a hyper operator';

throws-like { my @a := gather { take 1; take 2 } }, X::TypeCheck::Binding,
    message => /'(1, 2).Seq'/, 'an error message shows the elements';

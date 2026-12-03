use Test;

# #20113: the `sort` listop has the candidates (&by, @values), (&by, +values),
# (@values) and (+values). A Callable followed by exactly one Positional binds
# (&by, @values) and is the comparator. Any other call that starts with a
# Callable binds (&by, +values) and (+values) equally well, and rakudo reports
# X::Multi::Ambiguous. Checked against rakudo.

plan 14;

is-deeply sort({ $_ }, (3, 1, 2)), (1, 2, 3), 'a Callable then a List: the comparator';
is-deeply sort({ $_ }, [3, 1, 2]), (1, 2, 3), 'a Callable then an Array';
is-deeply sort({ $_ }, 1..3), (1, 2, 3), 'a Callable then a Range';
is-deeply sort({ $_ }, (3, 1).Seq), (1, 3), 'a Callable then a Seq';
is-deeply sort(-> $a, $b { $b <=> $a }, (3, 1, 2)), (3, 2, 1), 'a two-argument comparator';
is-deeply sort(3, 1, 2), (1, 2, 3), 'no Callable: the values';

throws-like { sort { $_ }, 3, 1, 2 }, X::Multi::Ambiguous,
    'a Callable then several values is ambiguous';
throws-like { sort -> $a, $b { $a <=> $b }, 3, 1 }, X::Multi::Ambiguous,
    '... with a two-argument comparator too';
throws-like { sort { $_ }, 3 }, X::Multi::Ambiguous, 'a Callable then one non-Positional';
throws-like { sort { $_ }, %(a => 1) }, X::Multi::Ambiguous, 'a Callable then a Hash';
throws-like { sort { $_ } }, X::Multi::Ambiguous, 'a Callable alone';
throws-like { sort *.abs, 3, -1 }, X::Multi::Ambiguous, 'a WhateverCode then several values';

my $message = (try { sort { $_ }, 3, 1, 2 }) // $!.message;
ok $message.starts-with("Ambiguous call to 'sort(Block, Int, Int, Int)'"),
    'the message names the call';
ok $message.contains('(&by, +values, *%_)') && $message.contains('(+values, *%_)'),
    '... and both candidates';

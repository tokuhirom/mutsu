use Test;

# `-> $x { ... } if C` runs as `if C -> $x { ... }` (#23597).

plan 25;

my @seen;
-> { @seen.push: 'if' } if 1;
-> { @seen.push: 'no' } if 0;
-> { @seen.push: 'unless' } unless 0;
-> { @seen.push: 'with' } with 3;
-> { @seen.push: 'without' } without Any;
is @seen.join(' '), 'if unless with without', 'a pointy block without parameters runs';

is (-> { 4 } if 1), 4, 'its value';
is (-> { 4 } if 0).raku, 'Empty', 'its value when the condition is false';
is (-> $x { $x + 1 } if 3), 4, 'the parameter is the tested value';
is (-> $x? { $x } with 3), 3, 'an optional parameter';
is (-> $x is copy { $x++; $x } if 3), 4, 'a copy parameter';
is (-> --> Int { 7 } if 1), 7, 'a return type';

my $sum = 0;
-> $y { $sum += $y } if $_ for 1..4;
is $sum, 10, 'inside a for modifier';

$_ = 3;
is (-> { 7 } when 3), 7, 'when';

sub twice($v) { -> $y { $y * 2 } if $v }
is twice(4), 8, 'as the last statement of a routine';

# The written forms.
$_ = 9;
my $got;
with 3 -> { $got = $_ }
is $got, 9, 'with 3 -> { } keeps the topic';
with Any -> { } orwith 3 -> { $got = $_ + 1 }
is $got, 10, 'orwith 3 -> { } keeps the topic';
with Any { } else -> { $got = $_ + 2 }
is $got, 11, 'else -> { } keeps the topic';
with Any { } orwith Any { } else -> { $got = $_ + 3 }
is $got, 12, 'else -> { } after orwith keeps the topic';
with Any { } orwith Int { } else { $got = $_ }
is $got.raku, 'Int', 'else { } after orwith has the tested value as its topic';

my @got;
with (1, 2) -> *@a { @got = @a }
is @got.raku, '[1, 2]', 'with -> *@a';
with (1, 2) -> +@a { @got = @a }
is @got.raku, '[1, 2]', 'with -> +@a';
with 3 -> *@a, *%h { @got = @a }
is @got.raku, '[3]', 'with -> *@a, *%h';
with Any { } orwith (3, 4) -> *@a { @got = @a }
is @got.raku, '[3, 4]', 'orwith -> *@a';
with 3 -> |c { $got = c.raku }
is $got, '\(3)', 'with -> |c';
if 1 -> *%h { $got = %h.elems }
is $got, 0, 'if -> *%h';
if 1 -> :$n { $got = $n.raku }
is $got, 'Mu', 'if -> :$n';
-> *%h { $got = %h.elems + 5 } if 1;
is $got, 5, '-> *%h { } if';

my $d = 1;
-> $x { my $d = 2; $got = $OUTER::d } if 1;
is $got, 1, 'OUTER:: in the block';
is (-> { my $d = 2; $OUTER::d } if 1), 1, 'OUTER:: in the block used as a term';

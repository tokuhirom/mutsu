use Test;

plan 5;

# A `whenever` over a plain value or list taps its `.Supply` (#22991).
my @got;
react { whenever 1 { @got.push: $_ } }
is-deeply @got, [1], 'whenever 1';

@got = ();
react { whenever (1, 2) { @got.push: $_ } }
is-deeply @got, [1, 2], 'whenever a list';

@got = ();
my @a = 3, 4;
react { whenever @a { @got.push: $_ } }
is-deeply @got, [3, 4], 'whenever an array';

@got = ();
react { whenever 1..2 { @got.push: $_; LAST @got.push: 'last' } }
is-deeply @got, [1, 2, 'last'], 'whenever a range runs LAST';

@got = ();
supply { whenever 5 { emit $_ * 2 } }.tap({ @got.push: $_ });
is-deeply @got, [10], 'whenever a value inside a supply block';

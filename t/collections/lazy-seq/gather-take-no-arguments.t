use Test;

# `take` and `take-rw` with no argument die as rakudo's `multi sub take()`
# candidate does (#20279); with arguments they take as before.

plan 7;

throws-like { gather { take() }.eager }, Exception,
    message => "take without parameters doesn't make sense", 'take()';
throws-like { gather { take }.eager }, Exception,
    message => "take without parameters doesn't make sense", 'a bare take';
throws-like { gather { take(|()) }.eager }, Exception,
    message => "take without parameters doesn't make sense", 'take of an empty slip';
throws-like { gather { take-rw() }.eager }, Exception,
    message => "take-rw without parameters doesn't make sense", 'take-rw()';
my &t = &take;
throws-like { gather { t() }.eager }, Exception,
    message => "take without parameters doesn't make sense", 'through &take';

is-deeply (gather { take(1); take(2, 3) }).List, (1, (2, 3)), 'take with arguments';
my $x = 5;
is-deeply (gather { take-rw($x) }).List, (5,), 'take-rw(...) in call form';

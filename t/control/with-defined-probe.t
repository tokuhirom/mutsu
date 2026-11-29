use Test;

# `with` / `without` test their value's definedness with the `.defined` call
# `andthen` / `orelse` make (#18274). A user `.defined` is still honored.

plan 10;

sub f() { fail "boom" }
sub probe-failure() { with f() { 'def' } else { 'undef' } }
is probe-failure(), 'undef', 'a Failure is undefined, and handled';

class Never { method defined { False } }
is (with Never.new { 'def' } else { 'undef' }), 'undef', 'a class .defined override';
class Always { method defined { True } }
is (with Always { 'def' } else { 'undef' }), 'def', 'an override on the type object';

my $m = 5 but role { method defined { False } };
is (with $m { 'def' } else { 'undef' }), 'undef', 'a role mixin .defined override';

is (with Int { 'def' } else { 'undef' }), 'undef', 'a type object';
is (with 0 { 'def' } else { 'undef' }), 'def', 'a false but defined value';
is (without Str { 'none' }), 'none', 'without on a type object';

my $calls = 0;
class Counted { method defined { $calls++; True } }
with Counted.new { }
is $calls, 1, 'a user .defined runs exactly once and its write is seen';

sub topic-defined($x) { given $x { .defined ?? 'y' !! 'n' } }
is topic-defined(Nil) ~ topic-defined(3), 'ny', '.defined on the topic';

my @seen;
for 1, Int, 'a' { with $_ { @seen.push($_) } }
is @seen.join(','), '1,a', 'with inside a loop';

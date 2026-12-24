use Test;

# A Range in a `$` variable is one `[ ]` subscript: its number of elements
# (#23706).

plan 20;

my $r = 1..3;
sub fresh { [5, 6, 7, 8] }
my @a = fresh;

is @a[$r], 8, 'a plain read';
is-deeply @a[$r]:kv, (3, 8), ':kv';
is-deeply @a[$r]:p, 3 => 8, ':p';
is @a[$r]:k, 3, ':k';
is @a[$r]:v, 8, ':v';
is-deeply @a[$r]:!k, 3, ':!k';
ok @a[$r]:exists, ':exists';
my $far = 1..9;
is-deeply @a[$far]:kv, (), ':kv of a missing element';
is-deeply @a[$far]:!kv, (9, Any), ':!kv of a missing element';

@a = fresh; @a[$r]++;
is-deeply @a, [5, 6, 7, 9], '++ after';
@a = fresh; is ++@a[$r], 9, '++ before';
@a = fresh; is @a[$r]--, 8, '-- after answers the old value';
is-deeply @a, [5, 6, 7, 7], 'and stores the new one';
@a = fresh; @a[$r] += 2;
is-deeply @a, [5, 6, 7, 10], '+=';

my $strings = 'a'..'c';
is @a[$strings], 10, 'a Range of strings counts its elements';
is-deeply @a[1..2]:kv, (1, 6, 2, 7), 'a Range that is not itemized is a slice';

my $endless = 1..*;
throws-like { @a[$endless] }, X::Numeric::CannotConvert, 'a Range without an end',
    message => 'Cannot convert Inf to Int';
throws-like { @a[$endless] = 1 }, X::Numeric::CannotConvert, 'and to assign';
throws-like { @a[$endless]++ }, X::Numeric::CannotConvert, 'and to step';

my %h = '1 2 3' => 'x';
is-deeply %h{$r}:exists, True, 'a hash takes it as one key';

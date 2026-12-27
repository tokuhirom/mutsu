use v6;
use Test;

# A Buf has no elements to remove one by one (#24812).

plan 6;

my $refused = 'Can not remove elements from a Buf';
my $b = Buf.new(1, 2, 3);
throws-like { my $x = $b[1]:delete; $x.sink }, Exception, 'one element', message => $refused;
throws-like { my $x = $b[0, 1]:delete; $x.sink }, Exception, 'a slice', message => $refused;
throws-like { my $x = $b[*-1]:delete:p; $x.value.sink }, Exception, 'with an adverb', message => $refused;
throws-like { my $x = $b[*]:delete; $x.sink }, Exception, 'every element', message => $refused;
my @a = $b, 1;
throws-like { my $x = @a[0][1]:delete; $x.sink }, Exception, 'of a Buf in an array', message => $refused;
is-deeply $b, Buf.new(1, 2, 3), 'and nothing was removed';

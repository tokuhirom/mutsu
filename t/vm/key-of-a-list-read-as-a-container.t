use Test;

# A key subscript of a list fails as rakudo words it, also where the element
# is wanted as a container.

plan 8;

my $error = /'Type Array does not support associative indexing.'/;
my $r = [42];
my @r = 1, 2;

throws-like { EVAL '$r<0>' }, Exception, message => $error, 'the answer of an EVAL';
throws-like { my $z := $r<a>; $z.sink }, Exception, message => $error, 'the source of a bind';
throws-like { my \z = @r<a>; z.sink }, Exception, message => $error, 'a sigilless name';
throws-like { my $z := @r<a b>; $z[0].sink }, Exception, message => $error, 'a slice';
sub f is rw { @r{'a'} }
throws-like { f().sink }, Exception, message => $error, 'the tail of an rw routine';
my $l = (1, 2);
sub g is rw { $l<a> }
throws-like { g().sink }, Exception, message => /'Type List does not support associative indexing.'/, 'a List';
sub h is rw { @r[0] }
h() = 7;
is-deeply @r, [7, 2], 'an index still reaches the element';
my %h;
sub k is rw { %h<a> }
k() = 1;
is-deeply %h, %(a => 1), 'and a key that of a hash';

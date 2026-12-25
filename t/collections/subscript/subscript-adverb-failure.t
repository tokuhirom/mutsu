use Test;

# Adverbs that do not go together give a Failure, which throws when it is used
# and not when it is stored (#24151).

plan 9;

my %h = a => 1;
my @a = 1, 2;

{
    my $r = %h<a>:k:v;
    isa-ok $r, Failure, 'a hash element';
    isa-ok $r.exception, X::Adverb, '... that holds X::Adverb';
}
{
    my $r = @a[0]:k:v;
    isa-ok $r, Failure, 'an array element';
    $r.so;
}
{
    my $r = @a[0, 1]:k:v;
    isa-ok $r, Failure, 'a slice';
    $r.so;
}
{
    my $r = %h<a>:zork;
    isa-ok $r, Failure, 'an unknown adverb';
    $r.so;
}
{
    my @r = %h<a>:k:v;
    is @r.elems, 1, 'one element of an array';
    @r[0].so;
}
throws-like { %h<a>:k:v; 1 }, X::Adverb, 'sunk';
throws-like { my $r = %h<a>:k:v; $r + 1 }, X::Adverb, 'used';
is (try { %h<a>:k:v; 1 }), Nil, 'in a try block';

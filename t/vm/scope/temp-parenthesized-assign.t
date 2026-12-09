use Test;

# A parenthesized `temp`/`let` answers the container it saved, so an
# assignment or a compound assignment writes through it, and the scope
# exit restores it (Typesafe::XHTML::Writer's `(temp $indent) += 2`).

plan 14;

my $i = 0;
sub plus { (temp $i) += 2; $i }
is plus(), 2, '(temp $x) += 2 sees the incremented value';
is $i, 0, '... and the scope exit restores it';

sub set { (temp $i) = 5; $i }
is set(), 5, '(temp $x) = 5';
is $i, 0, '... restored';

sub value-of { my $r = ((temp $i) = 7); $r }
is value-of(), 7, 'the assignment answers the assigned value';
is $i, 0, '... restored';

my %h = a => 1;
sub hash-elem { (temp %h<a>) += 10; %h<a> }
is hash-elem(), 11, '(temp %h<k>) += 10';
is %h<a>, 1, '... restored';

my @a = 1, 2;
sub array-elem { (temp @a[1]) *= 5; @a[1] }
is array-elem(), 10, '(temp @a[1]) *= 5';
is-deeply @a, [1, 2], '... restored';

sub whole-array { (temp @a) = 7, 8, 9; @a.elems }
is whole-array(), 3, '(temp @a) = LIST';
is-deeply @a, [1, 2], '... restored';

my $u;
sub defined-or { (temp $u) //= 7; $u }
is defined-or(), 7, '(temp $x) //= 7';
nok $u.defined, '... restored';

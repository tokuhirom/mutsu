use Test;

# `%h is copy` is `my %h = arg`: a fresh Hash whose values sit in Scalar
# containers, even when the argument stores its values bare (a slurpy
# `*%h`, a Map, a Match's capture map). Math::Symbolic's `evaluate`
# (`*%vals is copy`, then `$_ = ... for %vals.values`) died with
# "Cannot assign to an immutable value" (#19869).

plan 10;

sub slurpy-copy(*%v is copy) {
    for %v.values { $_ = $_ * 10 }
    %v
}
is-deeply slurpy-copy(a => 1, b => 2), {a => 10, b => 20},
    'for over the values of a *%h is copy writes the hash';

sub slurpy-copy-var(*%v is copy) { %v<a>.VAR.^name }
is slurpy-copy-var(a => 1), 'Scalar', '*%h is copy values are Scalar containers';

sub slurpy-plain(*%v) { for %v.values { $_ = 0 }; 'lived' }
throws-like { slurpy-plain(a => 1) }, Exception,
    'a plain *%h still binds bare values';

class C {
    method m(*%v is copy) { $_ = 7 for %v.values; %v }
}
is-deeply C.m(b => 1), {b => 7}, 'method *%h is copy values are writable';

sub map-copy(%h is copy) {
    my $type = %h.WHAT;
    %h<a> = 2;
    $_ = $_ + 1 for %h.values;
    ($type, %h)
}
my ($type, %got) = map-copy(Map.new((a => 1)));
is $type.^name, 'Hash', '%h is copy of a Map is a Hash';
is-deeply %got, {a => 3}, '%h is copy of a Map is mutable';

my %orig is Map = a => 1;
map-copy(%orig);
is-deeply %orig, Map.new((a => 1)), 'the Map argument is untouched';

"x" ~~ / $<n>=x /;
sub match-copy(%h is copy) { %h<n> = 1; $_ = 5 for %h.values; %h<n> }
is match-copy($/.hash), 5, '%h is copy of a capture map is writable';

sub hash-copy(%h is copy) { $_ = 9 for %h.values; %h }
my %src = a => 1;
is-deeply hash-copy(%src), {a => 9}, '%h is copy of a Hash is writable';
is-deeply %src, {a => 1}, 'the Hash argument is untouched';

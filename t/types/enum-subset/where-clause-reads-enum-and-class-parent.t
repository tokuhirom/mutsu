use v6;
use Test;

# Values and types a `where` clause and a multi dispatch compare.

plan 9;

enum IT (Ext => 1, Free => 0);
sub f(:$t where IT::Ext) { "ext" }
my @a = Ext, Free;
is f(:t(Ext)), 'ext', 'an enum value';
is f(:t(@a[0])), 'ext', 'an enum value out of an array';
dies-ok { f(:t(@a[1])) }, 'another value of the enum';

sub g(UInt :V($version)! where 1 | 2, :$w where { $version == 2 }) { $version }
is g(:V(2), :w), 2, 'a where clause reads an earlier named parameter';

class B1 does Blob[uint8] is repr('VMArray') { }
multi m(B1 $x) { 'b1' }
multi m(Blob $x) { 'blob' }
is m(B1.new(1)), 'b1', 'a class that does Blob[uint8] is narrower than Blob';
is m(Blob.new(1)), 'blob', 'a Blob is no such class';

class B2 does Blob[uint8] is repr('VMArray') {
    multi method c(::?CLASS $_) { 1 }
    multi method c(Blob $_) { 2 }
}
is B2.new.c(B2.new), 1, 'the same for methods';

role Named { }
class H {
    has $!id = 'q' but Named;
    method id is rw { $!id }
}
my $h = H.new;
$h.id = 'z';
is $h.id, 'z', 'an `is rw` method that returns a value with a role is assignable';
$h.id = 'y' but Named;
$h.id = 5;
is $h.id, 5, 'twice';

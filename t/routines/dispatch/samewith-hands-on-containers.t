use Test;

# `samewith` hands its variables on: a term or `is rw` parameter of the next
# activation stores into them.
plan 26;

multi p(\h)     { samewith(h, 5) }
multi p(\h, $z) { h = h + $z }
my $v = 11;
p($v);
is $v, 16, 'a multi reaches the variable through its term';
{
    my $h = 1;
    p($h);
    is $h, 6, 'also one named as the term';
}
my @e = 1, 2;
p(@e[1]);
is-deeply @e, [1, 7], 'an array element';
my %e = a => 1;
p(%e<a>);
is %e<a>, 6, 'a hash element';
throws-like { p(3) }, X::Assignment::RO, 'a value stays one';

sub s(\h, $z = 0) { $z ?? (h = h + $z) !! samewith(h, 5) }
s($v);
is $v, 21, 'a sub that is no multi';
sub rec(\h, $n) { $n ?? samewith(h, $n - 1) !! (h = 77) }
rec($v, 4);
is $v, 77, 'several activations deep';
sub two(\a, \b, $z = 0) { $z ?? (b = 50) !! samewith(b, a, 1) }
my ($a, $b) = 1, 2;
two($a, $b);
is "$a $b", '50 2', 'terms that change places';
sub ty(Int \t, $z = 0) { $z ?? (t = 6) !! samewith(t, 1) }
my Int $ti = 2;
ty($ti);
is $ti, 6, 'a typed term';

multi own($h is copy) { my $l = 3; samewith($l, 5); $l }
multi own(\h, $z)     { h = $z }
is own(1), 5, 'a variable of the routine itself';
multi block(\h)     { my $c = { samewith(h, 5) }; $c() }
multi block(\h, $z) { h = h + $z }
$v = 1;
block($v);
is $v, 6, 'from a block of the routine';
multi rw($x is rw)     { samewith($x, 5) }
multi rw($x is rw, $z) { $x = $x + $z }
rw($v);
is $v, 11, 'an `is rw` parameter';

class K {
    method o(\h, $z = 0)        { $z ?? (h = h + $z) !! samewith(self, h, 5) }
    method rw($x is rw, $z = 0) { $z ?? ($x = $x + $z) !! samewith(self, $x, 5) }
    method two(\a, \b, $z = 0)  { $z ?? (b = 50) !! samewith(self, b, a, 1) }
    method l($x, $z = 0)        { my $l = [1, 2]; $z ?? $x.elems !! samewith(self, $l, 5) }
    multi method m(\h)          { samewith(h, 5) }
    multi method m(\h, $z)      { h = h + $z }
}
$v = 1;
K.o($v);
is $v, 6, 'a method';
K.new.o($v);
is $v, 11, 'the same on an object';
K.rw($v);
is $v, 16, 'its `is rw` parameter';
K.m($v);
is $v, 21, 'a multi method';
($a, $b) = 1, 2;
K.two($a, $b);
is "$a $b", '50 2', 'a method whose terms change places';
is K.l(1), 2, 'a plain parameter gets the array';

# What a parameter without a container gets does not change.
sub plain(\h, $z = 0) { $z ?? h.elems !! do { my $l = $(1, 2); samewith($l, 1) } }
is plain(1), 2, 'an itemized list';
sub flat(*@a) { @a > 2 ?? @a.elems !! do { my $l = [3, 4]; samewith($l, 1, 2) } }
is flat(1), 3, 'which a slurpy does not flatten';
sub agg(@a, $z = 0) { $z ?? @a.elems !! do { my $l = [3, 4, 5]; samewith($l, 1) } }
is agg([1]), 3, 'an array parameter';
sub copy($s is copy, $z = 0) { if $z { $s++; $s } else { my $l = 3; samewith($l, 1) ~ $l } }
is copy(1), '43', 'a copy leaves the variable';
sub named($x, :$z) { $z.defined ?? "$x $z" !! samewith($x, :z($x)) }
is named(4), '4 4', 'a named argument';
sub cap(|c) { c.elems > 1 ?? c.raku !! do { my $l = 3; samewith($l, 1) } }
is cap(1), '\(3, 1)', 'a capture';

# A store into an attribute or a dynamic variable handed on by a lone method
# arrives there, or is refused; it is never lost without a word.
class HandsOnPlaces {
    has $.v = 3;
    method attribute(\a, $n = 0) { $n ?? (a = a + 1) !! samewith(self, $!v, 1) }
    method dynamic(\a, $n = 0) {
        my $*D = 7;
        return a = a + 1 if $n;
        samewith(self, $*D, 1);
        $*D
    }
}
{
    my $o = HandsOnPlaces.new;
    my $z = 5;
    my $stored = try { $o.attribute($z); True };
    ok !$stored || $o.v == 4, 'an attribute: stored, or refused';
    my $seen = try $o.dynamic($z);
    ok !$seen.defined || $seen == 8, 'a dynamic variable: stored, or refused';
}

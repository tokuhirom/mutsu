use Test;

# A `.clone` twiddle for an `@`/`%` attribute is assigned into the clone's own
# container, as `new` does: writes through the clone never reach the caller's
# Array/Hash (#21522).

plan 9;

class C {
    has %.h is rw;
    has @.a is rw;
    method clone { nextwith(:%!h, :@!a, |%_) }
}
my $c = C.new(h => {x => 1}, a => [1, 2]);
my $d = $c.clone;
$d.h = (y => 2);
$d.a = (9,);
is-deeply $c.h, {x => 1}, 'reassigning the clone\'s hash attribute leaves the original';
is-deeply $c.a, [1, 2], 'reassigning the clone\'s array attribute leaves the original';

my $e = C.new(h => {x => 1});
my $f = $e.clone(h => $e.h);
$f.h<z> = 3;
is-deeply $e.h, {x => 1}, 'storing a key through the clone leaves the passed hash';

class D { has Int @.a; has Str %.h }
my @x = 1, 2;
my %y = k => 'v';
my $g = D.new.clone(a => @x, h => %y);
nok $g.a === @x, 'the twiddled array is not the caller\'s';
@x.push(3);
%y<j> = 'w';
is-deeply $g.a, Array[Int].new(1, 2), 'a later push to the caller\'s array does not show';
is $g.h.raku, (my Str % = k => 'v').raku, 'a later store to the caller\'s hash does not show';
throws-like { $g.a.push('s') }, X::TypeCheck::Assignment, 'the fresh container keeps the element type';

my $arr = [5, 6];
is D.new.clone(a => $arr).a.elems, 2, 'an itemized array twiddle is assigned element-wise';

class E { has @.a }
my $o = E.new(a => [1]);
my $p = $o.clone(:x);
$p.a.push(2);
is-deeply $o.a, [1, 2], 'an untwiddled attribute still shares its buffer, as on rakudo';

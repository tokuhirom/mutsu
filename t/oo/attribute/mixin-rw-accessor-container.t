use Test;

# #24496: an `is rw` accessor that a mixed-in role brings answers the container.

plan 21;

role R { has $.a is rw = 1; has @.b is rw; has $.c = 3; method d is rw { $!a } }
sub g($x is rw) { $x = 8 }

{ my $o = 5 but R; is $o.a.VAR.^name, 'Scalar', '`.VAR`' }
{ my $o = 5 but R; my $z := $o.a; $z = 9; is $o.a, 9, 'a bind' }
{ my $o = "s" but R; my \z = $o.a; z = 3; is $o.a, 3, 'a sigilless bind' }
{ my $o = 5 but R; my %h; %h<k> := $o.a; %h<k> = 6; is $o.a, 6, 'a bind of an entry' }
{ my $o = 5 but R; g($o.a); is $o.a, 8, 'an `is rw` parameter' }
{ my $o = [1, 2] but R; g($o.a); is $o.a, 8, 'of an Array' }
{ my $o = sub { 3 } but R; g($o.a); is $o.a, 8, 'of a routine' }
{ my $o = 5 but R; g($o.d); is $o.a, 8, 'an `is rw` method' }
{ my $o = 5 but R; my $p = $o; g($o.a); is $p.a, 8, 'every holder of the object sees it' }
{ my $o = 5 but R; $_ = 7 for $o.a; is $o.a, 7, 'a loop' }
{ my $o = 5 but R; given $o.a { $_ = 12 }; is $o.a, 12, '`given`' }
{ my $o = 5 but R; ($o.a, my $q) = 4, 5; is $o.a, 4, 'a list assignment' }
{ my $o = 5 but R; my $z = \($o.a); $z[0] = 3; is $o.a, 3, 'a Capture' }
{ my $o = 5 but R; $o.a = 3; my $z := $o.a; $o.a = 4; is $z, 4, 'a store before and after' }
{ my $o = 5 but R; my @l = $o.a, 2; @l[0] = 9; is $o.a, 1, 'a copy is a copy' }
{ my $o = 5 but R; my @x := $o.b; @x.push(3); is $o.b, [3], 'an `@` attribute' }

dies-ok { my $o = 5 but R; g($o.c) }, 'a read-only accessor answers a value';
{
    my $o = 5 but role { has Int $.a is rw = 1 };
    my $z := $o.a;
    throws-like { $z = "x" }, X::TypeCheck, 'the type of the attribute is kept';
    $z = 4;
    is $o.a, 4, 'and a fitting value is stored';
}
{
    role S[::T] { has T $.a is rw }
    my $o = 5 but S[Int];
    g($o.a);
    is $o.a, 8, 'a parametric role';
    throws-like { my $z := $o.a; $z = "x" }, X::TypeCheck, 'whose type is kept';
}

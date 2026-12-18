use Test;

# Element stores into a typed `@`/`%` local, and stores of objects, take the
# lean element lane when the value plainly is of the element type
# (ADR-22584 slice 3). These are the behaviours that lane must keep.

plan 20;

class C { method who { 'C' } }
class D is C { }
role R { }
class E does R { }
class P { has $.v is rw }

my C %h; my Int %i; my Str @s; my C @a; my R %r; my %u; my @ua;
for ^3 -> $n {
    %h<k> = C.new; @a[$n] = C.new; %i{$n} = $n; @s[$n] = "s$n";
    %h<d> = D.new; %r<e> = E.new;
    %u<o> = P.new(v => $n); @ua[$n] = P.new(v => $n);
}
is-deeply %h.keys.sort.List, <d k>, 'typed hash keys';
is %h<k>.who, 'C', 'class instance stored';
is %h<d>.^name, 'D', 'subclass instance stored';
is %r<e>.^name, 'E', 'role doer stored';
is-deeply %i, (my Int % = 0 => 0, 1 => 1, 2 => 2), 'Int hash';
is-deeply @s.List, <s0 s1 s2>, 'Str array';
is @a.elems, 3, 'class-typed array';
is %h.of.^name, 'C', 'hash keeps its element type';
is @a.of.^name, 'C', 'array keeps its element type';
is %h<k>.VAR.of.^name, 'C', 'element container keeps its type';

throws-like { %h<x> = 42 }, X::TypeCheck::Assignment, 'Int refused by C hash';
throws-like { %i<x> = 'str' }, X::TypeCheck::Assignment, 'Str refused by Int hash';
throws-like { @a[9] = E.new }, X::TypeCheck::Assignment, 'other class refused by C array';
lives-ok { %i<y> = True }, 'Bool is an Int';

is %u<o>.v, 2, 'object in an untyped hash';
my $o = P.new(v => 1);
%u<p> = $o;
$o.v = 5;
is %u<p>.v, 5, 'the stored object is the same object';
my %seen;
%seen{.v}++ for @ua;
is-deeply %seen.keys.sort.List, ('0', '1', '2'), 'objects in an untyped array';

%h<k> = Nil;
ok %h<k> === C, 'Nil resets the element to the type object';

my C %bound := %h;
%bound<z> = C.new;
is %h<z>.^name, 'C', 'store through a bound name';

sub in-sub() { my C %l; %l<a> = C.new for ^2; %l<a>.who }
is in-sub(), 'C', 'typed hash in a sub';

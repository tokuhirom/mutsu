use Test;

# An element nothing was written to reads as the nominal type object of its
# container, also where a block, a routine or a binding hands out the element's
# container. Expected values checked against rakudo.

plan 17;

my Int:D @a;
my Int:D %h;
my Int() @c;
my $made = Array[Int:D].new;

is (-> Int:D @v { @v[0] }(@a)).raku, 'Int', 'an element at the end of a block';
is (-> Int:D @v { @v[^2] }(@a)).raku, '(Int, Int)', 'a slice at the end of a block';
is (-> %v { %v<a> }(%h)).raku, 'Int', 'a hash value at the end of a block';
is (-> Int:D %v { %v<a b> }(%h)).raku, '(Int, Int)', 'a hash slice at the end of a block';
is (sub { @a[0] }()).raku, 'Int', 'an element at the end of a sub';
is (sub (Int:D @v) { @v[^2] }(@a)).raku, '(Int, Int)', 'a slice at the end of a sub';

{ my \e = @a[0]; is e.raku, 'Int', 'an element bound to a sigilless name' }
{ my $e := @a[0]; is $e.raku, 'Int', 'an element bound to a scalar' }
{ my \e = %h<a>; is e.raku, 'Int', 'a hash value bound to a sigilless name' }
{ my \e = @c[0]; is e.raku, 'Int', 'an element of a coercion type' }
{ my $e := @a[0]; $e = 5; is-deeply @a[0], 5, 'the bound element is still written to'; @a = () }
for @a[0] { is .raku, 'Int', 'an element as the topic' }

is @a[0].raku, 'Int', 'the element itself';
is $made[0].raku, 'Int:D', 'an element of Array[Int:D].new';
{ my $e := $made[0]; is $e.raku, 'Int:D', 'the same, bound' }
is (sub { $made[^2] }()).raku, '(Int:D, Int:D)', 'the same, a slice at the end of a sub';

my Int @i is default(4);
{ my $e := @i[3]; is $e, 4, 'a default wins' }

use Test;

# A package-qualified array or hash interpolates in a string (#23635).

plan 8;

our @g = 5, 6;
our %h = k => 'v';
my @x = 7, 8;
module Foo { our @list = 1, 2; our %map = a => 3; module Bar { our @deep = 9, } }

is "@MY::x[0]", '7', '`@MY::x[0]`';
is "@OUR::g[1] and @g[0]", '6 and 5', '`@OUR::g[1]`';
is "%OUR::h<k>", 'v', '`%OUR::h<k>`';
is "@Foo::list[]", '1 2', '`@Foo::list[]`';
is "%Foo::map<a>!", '3!', '`%Foo::map<a>`';
is "@Foo::Bar::deep[0]", '9', 'a package of a package';
is "a@Foo::list", 'a@Foo::list', 'without a subscript it is text';
is "@x[0]::y", '7::y', 'a `::` after the subscript is text';

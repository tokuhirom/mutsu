use Test;

# #18267: a call site whose receivers alternate between several classes
# keeps one cached answer per class. Each class must keep getting its own
# method, and a newly seen class at a warm site must dispatch correctly.

plan 5;

class Circle   { has $.r; method area { 3 * $!r * $!r } }
class Rect     { has $.w; has $.h; method area { $!w * $!h } }
class Triangle { has $.b; has $.h; method area { $!b * $!h div 2 } }
class Square is Rect { method area { 'square' } }

my @shapes;
for ^30 -> $i {
    @shapes.push: Circle.new(r => 1), Rect.new(w => 2, h => 3), Triangle.new(b => 4, h => 5);
}
my $total = 0;
for ^5 { for @shapes -> $s { $total += $s.area } }
is $total, 5 * 30 * (3 + 6 + 10), 'a polymorphic site answers each class';

my @seen = @shapes.head(6).map({ .area });
is @seen.join(','), '3,6,10,3,6,10', 'in alternation';

# A subclass at the same warm site gets its own override.
my @mixed = |@shapes.head(3), Square.new(w => 1, h => 1), |@shapes.head(3);
my @got;
for @mixed -> $s { @got.push: $s.area }
is @got.join(','), '3,6,10,square,3,6,10', 'a new class at a warm site';

# Accessors through one polymorphic site.
my @h;
for (Rect.new(w => 1, h => 7), Triangle.new(b => 1, h => 8)) xx 3 -> ($a, $b) {
    @h.push: $a.h, $b.h;
}
is @h.join(','), '7,8,7,8,7,8', 'a polymorphic accessor site';

# Alternating receivers built in a map, called at one site.
my $sum = 0;
my @objs = (^40).map: -> $n { $n %% 2 ?? Rect.new(w => $n, h => 1) !! Triangle.new(b => $n, h => 2) };
for @objs -> $o { $sum += $o.area }
is $sum, (^40).map({ $_ %% 2 ?? $_ !! $_ }).sum, 'a site over many receivers';

use Test;

# `.raku` of a structure that holds itself declares a name for the node that
# the walk comes back to, wherever in the structure that is, and names it after
# its type.
plan 14;

# The addresses in the names differ from run to run; the names must agree.
sub shape($text) {
    my %seen;
    $text.subst(/ (Array||Hash||List) '_' (\d+) /, { $0 ~ '_' ~ (%seen{$1} //= %seen + 1) }, :g)
}

my @a = 1;
@a.push(@a);
is shape(@a.raku), '((my @Array_1) = [1, @Array_1])', 'an array';
my @outer = 2, @a;
is shape(@outer.raku), '[2, ((my @Array_1) = [1, @Array_1])]', 'inside another array';
is shape((1, @a).raku), '(1, ((my @Array_1) = [1, @Array_1]))', 'inside a list';
my @twice = @a, @a;
is shape(@twice.raku), '[((my @Array_1) = [1, @Array_1]), ((my @Array_1) = [1, @Array_1])]',
    'twice inside another array';

my @x = 1;
my @y = 2, @x;
@x.push(@y);
my @both = 3, @y, @x;
is shape(@both.raku),
    '[3, ((my @Array_1) = [2, [1, @Array_1]]), ((my @Array_2) = [1, [2, @Array_2]])]',
    'two arrays that hold each other';

my $l = (1, my $e);
$e = $l;
is shape($l.raku), '(my \List_1 = $(1, List_1))', 'a list';
is shape((2, $l).raku), '(2, (my \List_1 = $(1, List_1)))', 'a list inside a list';
my @l = $l,;
is shape(@l.raku), '[(my \List_1 = (1, List_1)),]', 'a list inside an array';

my %h;
%h<a> = %h;
is shape(%h.raku), '((my %Hash_1) = {:a(%Hash_1)})', 'a hash';
my %g = b => %h;
is shape(%g.raku), '{:b(((my %Hash_1) = ${:a(%Hash_1)}))}', 'inside another hash';
my %w = 'b c' => %h;
is shape(%w.raku), '{"b c" => ((my %Hash_1) = ${:a(%Hash_1)})}', '... under a key that is no word';
my $h = %h;
is shape($h.raku), '((my %Hash_1) = ${:a(%Hash_1)})', 'a hash in a scalar';

class C { has $.x }
is shape(C.new(x => %h).raku), 'C.new(x => ((my %Hash_1) = ${:a(%Hash_1)}))', 'a hash in an attribute';
is shape(C.new(x => @a).raku), 'C.new(x => ((my @Array_1) = $[1, @Array_1]))', 'an array in an attribute';

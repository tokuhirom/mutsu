use Test;

# A `for` over an object with a `map` of its own calls it where the loop is a
# call of `.map` in rakudo (#25109).

plan 30;

class Counted does Iterable {
    has $.calls = 0;
    method iterator { (1, 2, 3).iterator }
    method map(|c) { $!calls++; nextsame }
}
class Fixed { method map(&c, *%n) { 5 } }
class Twice { method map(&c, *%n) { c(8); c(9) } }

my $evaluated = 0;
my $s = Counted.new;
my @r = do for $s<> -> $x { $x * 2 };
is-deeply @r, [2, 4, 6], 'the values of a loop';
is $s.calls, 1, 'came from the own map';
@r = ($_ for $s<>);
is $s.calls, 2, 'so do those of a loop modifier';
is-deeply @r, [1, 2, 3], 'with its values';
@r = do for $s<> { next if $_ == 2; $_ };
is-deeply @r, [1, 3], 'next in the block';
for $s<> { FIRST 1 }
is $s.calls, 4, 'a loop with FIRST';
for $s<> -> *@r { }
is $s.calls, 5, 'a loop with a slurpy parameter';
for $s<> -> $x, |c { }
is $s.calls, 6, 'a loop with a capture parameter';
for $s<> { my $x = $_ }
for $s<> -> $x { my $y = $x }
for $s<> { ENTER $evaluated++; LEAVE $evaluated-- }
is $s.calls, 6, 'a loop without these walks the iterator';
my @items = do for $s { 7 };
is-deeply @items, [7], 'an itemized source is one item';
is $s.calls, 6, 'whose map is not called';
sub first-of($o) { do for $o<> { return $_ } }
is first-of($s), 1, 'return leaves the routine from the block';

is-deeply (do for Fixed.new { 3 }), (5,).List, 'an answer that is no list';
is-deeply (do for Fixed { 3 }), (5,).List, 'a type object as the source';
is-deeply (do for (Fixed.new,) { 3 }), (3,).List, 'a list that holds the object';
sub make { $evaluated++; Fixed.new }
is-deeply (do for make() { 3 }), (5,).List, 'a call as the source';
is $evaluated, 1, 'is made once';

my $sum = 1;
@r = do for Twice.new { $sum += $_; $sum };
is $sum, 18, 'the block writes the variables around the loop';
is-deeply @r, [18], 'and answers the call';
@r = do for Twice.new { do for Twice.new { $_ * 10 } };
is-deeply @r, [90], 'a loop in a loop';

my @a = 1, 2;
@r = do for @a { $_++ };
is-deeply @a, [2, 3], 'a loop over an array still writes its elements';
my %h = a => 1;
@r = do for %h.values { $_++ };
is %h<a>, 2, 'and one over the values of a hash';

class Lazy { method map(&c, *%n) { (1, 2, 3).map(&c) } }
my @seen;
for Lazy.new { FIRST @seen.push("first"); @seen.push($_) }
is @seen.join(" "), "first 1 2 3", 'the Seq the own map answers is run';
my $label;
class Labelled { method map(&c, *%n) { $label = %n<label>; c(1) } }
NAMED: for Labelled.new { FIRST 1 }
isa-ok $label, Label, 'the own map gets the label';
my @left;
LEFT: for $s<> { FIRST @left.push("first"); last LEFT if $_ == 2; @left.push($_) }
is @left.join(" "), "first 1", 'a loop that leaves by its label';

# A deferral from the own method reads the class's own iterator.
class Deferring does Iterable {
    method iterator { (3, 1, 2).iterator }
    method map(|c)  { callsame }
    method grep(|c) { callsame }
    method sort(|c) { nextsame }
    method head(|c) { nextsame }
    method sum      { callsame }
}
my $d = Deferring.new;
is-deeply $d.map(* + 1).List, (4, 2, 3), 'map';
is-deeply $d.grep(* > 1).List, (3, 2), 'grep';
is-deeply $d.sort.List, (1, 2, 3), 'sort';
is-deeply $d.head(2).List, (3, 1), 'head';
is $d.sum, 6, 'sum';

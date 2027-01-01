use Test;
use lib $*PROGRAM.parent(3).add('lib');
use ClosureBodyOperators;

# A block that reads only its own parameter is built without a snapshot of the
# scope around it, also when its operators and subscripts stand under a `use`
# that may import candidates for them. Each block is made and called twice.

plan 22;

my $p = Pt.new(v => 2);
my @hashes = { :a(1) }, { :b(2) };

for 1, 2 -> $round {
    is @hashes.first(-> %x { %x<b>:exists })<b>, 2, "round $round: :exists in a matcher";
    is @hashes.grep(-> %x { %x<b>:!exists }).elems, 1, "round $round: :!exists in a matcher";
    is @hashes.map(-> $x { $x<a> // 'none' }).join(','), '1,none', "round $round: // after a subscript";
    is (1, 2, 3).first(-> $x { $x + 1 == 3 }), 2, "round $round: arithmetic and a comparison";
    is ('a', 'b').map(-> $x { "<$x>" }).join, '<a><b>', "round $round: interpolation";
    is (-> $x { ($x + $x).v })($p), 4, "round $round: an imported + answers";
    is (-> $x { $x === $x })($p), 'same-2-2', "round $round: an imported === answers";
    is (-> $x { $x<a>:exists })($p), True, "round $round: an object's own EXISTS-KEY";
    is (-> $x { $x<k> })($p), 'k2', "round $round: an object's own AT-KEY";
    is (-> $x { $x // 'hollow' })(Hollow.new), 'hollow', "round $round: an object's own .defined";
}

{
    # The same operators in a block that does use the scope around it.
    my sub made($base) { -> %x { %x<n> + $base == 5 } }
    my @made = made(2), made(3);
    is @made.map({ .({ :n(3) }) }).List, (True, False), 'each block keeps its own variable';
    my @rows = { :n(1) }, { :n(2) };
    my $seen = 0;
    @rows.first(-> %x { $seen++; %x<n> == 2 });
    is $seen, 2, 'a block that writes a variable around it';
}

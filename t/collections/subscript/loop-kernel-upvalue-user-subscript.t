use Test;

# A loop kernel reads a captured array's elements through the core subscript
# only while no user `postcircumfix:<[ ]>` candidate can answer; that is
# checked once per kernel entry (#18274). A candidate declared in the program
# keeps the reads on the general path, which dispatches to it.

plan 3;

class Doubling is Array { }
multi sub postcircumfix:<[ ]>(Doubling:D \a, Int:D $i) is rw { a.AT-POS($i) * 2 }

sub run-with(\arr) {
    my @c := arr;
    my $blk = { my $s = 0; for ^40 -> $i { $s += @c[$i +& 3] }; $s };
    $blk()
}

my @plain = 1, 2, 3, 4;
is run-with(@plain), 100, 'a plain captured array reads through the core subscript';

my $d = Doubling.new(1, 2, 3, 4);
is run-with($d), 200, 'a user candidate answers for the arrays it accepts';

is run-with(@plain), 100, 'and plain arrays are still read correctly afterwards';

use Test;

# Reduced from Algorithm::Heap::Binary's merge test.
class SliceOwner {
    has @.data;

    method new(*@input) {
        my @data = @input;
        self.bless(:@data)
    }

    submethod BUILD(:@data) {
        @!data := @data;
        self.swap
    }

    method swap {
        @!data[0, 1] = @!data[1, 0];
    }
}

my @data = 1, 2;
my $owner = SliceOwner.new(|@data);
is-deeply $owner.data, [2, 1], 'slice assignment updates the bound attribute';
is-deeply @data, [1, 2], 'the caller array with the same name is untouched';

done-testing;

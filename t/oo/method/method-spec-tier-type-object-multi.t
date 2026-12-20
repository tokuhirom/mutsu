use Test;

# ADR-22739: a multi method called on a type object, and with hash-element
# containers as arguments, gets a call plan, so a specialized body calls it
# (ML::TriesWithFrequencies' `Trie.create` -> `self.merge(...)`). The winner
# must still follow the arguments' types on every call.

plan 4;

class N {
    has $.v;
    proto method join(|) {*}
    multi method join(N $a, N $b) { N.new(v => $a.v + $b.v) }
    multi method join(N $a, Int $b) { N.new(v => $a.v * $b) }
    method sum(@xs) {
        return @xs[0] if @xs.elems == 1;
        my $h = @xs.elems div 2;
        self.join(self.sum(@xs[^$h]), self.sum(@xs[$h .. *]));
    }
}

my @ns = (1..64).map({ N.new(v => $_) });
my $total;
for ^20 { $total = N.sum(@ns) }
is $total.v, 2080, 'a recursive multi call on the type object';

my %h = a => N.new(v => 3), b => N.new(v => 4), c => 5;
my @got;
for ^300 -> $i {
    @got.push: N.join(%h<a>, $i %% 2 ?? %h<b> !! %h<c>).v;
}
is @got[0], 7, 'an element container holding an N picks the N candidate';
is @got[1], 15, 'an element container holding an Int picks the Int candidate';
is @got.sum, 150 * 7 + 150 * 15, 'the winner follows each call';

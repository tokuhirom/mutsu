# The variables the cells of `expected.tsv` use, and the sub that prints a cell.
# Read by `scripts/gen-builtin-binding.raku` and `tests/builtin_binding.rs`.
my @var = 3, 1, 2;
my $list = (3, 1, 2);
my $array = [3, 1, 2];
my $range = 1..3;
my \sigilless = [3, 1, 2];
my @nested = [3, 1, 2], [4, 5];
my $bound := @nested[0];
my %hash = a => 1;
my $hash = { a => 1 };
my Int @typed = 3, 1, 2;
my int @native = 3, 1, 2;
my $set = set(7);
class SubList is List { }
my $sublist = SubList.new(3, 1, 2);

# An infinite source, and the number of elements it has handed out.
my $pulled = 0;
sub endless { $pulled = 0; (1..Inf).map({ $pulled++; $_ }) }

# A set, a bag or a mix prints its elements in sorted order. A junction of them
# would answer the type check, so it is asked for by name first.
sub show(Mu \result) {
    result.^name ne 'Junction' && result ~~ QuantHash
        ?? "{result.^name}({result.pairs.map(*.raku).sort.join(', ')})"
        !! result.raku
}

sub cell(Int $number, &code) {
    my $text = try { my \result = code(); show(result) };
    $text = "dies with {$!.^name}" if $!;
    say $number, "\t", $text.subst(/\s+/, ' ', :g);
}

use Test;

# `.raku` writes a key as a colonpair only when it is an identifier.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢say ("k-5" => 1).raku｣
        => ｢"k-5" => 1
｣,
    ｢say {"k-5" => 1, "a'5" => 2, "a-b5"=>3, "a--b"=>4, "a-"=>5, "é"=>6, "a b"=>7}.raku.comb.sort.join｣
        => ｢                 """"""""""'(()),,,,,,-----1234555567::=====>>>>>aaaaabbbk{}é
｣,
    ｢say Map.new(("k-5", 1)).raku｣
        => ｢Map.new(("k-5" => 1))
｣,
    ｢say \(|("k-5" => 1)).raku｣
        => ｢\("k-5" => 1)
｣,
    ｢say \(|{"k-5" => 1}).raku｣
        => ｢\("k-5" => 1)
｣,
    ｢say \(|{"k 5" => 1}).raku｣
        => ｢\("k 5" => 1)
｣,
    ｢say \(|{"k-5" => True}).raku｣
        => ｢\("k-5" => Bool::True)
｣,
    ｢say ("k-5" => False).raku｣
        => ｢"k-5" => Bool::False
｣,
    ｢say ("a'b" => False).raku｣
        => ｢:!a'b
｣,
    ｢my Int %h = "k-5" => 1; say %h.raku｣
        => ｢(my Int % = "k-5" => 1)
｣,
    ｢say ("5" => 1).raku｣
        => ｢"5" => 1
｣,
    ｢say ("a::b" => 1).raku｣
        => ｢"a::b" => 1
｣,
    ｢say ("a-é" => 1).raku｣
        => ｢:a-é(1)
｣,
    ｢say ("_-_" => 1).raku｣
        => ｢:_-_(1)
｣,
    ｢say Pair.new("a-5", 3).raku｣
        => ｢"a-5" => 3
｣,
    ｢say {"a-5" => 3}.Capture.raku｣
        => ｢\("a-5" => 3)
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}

use v6;
use Test;

# A sunk list, `and`/`or`/`xor` chain, conditional or declaration tail warns
# for each part that is dropped, named by its source text and pointed at
# (#24063). This file passes under both mutsu and raku.

my @cases =
    '1 xor 3; say 9'                  => ['constant integer 3' => '1 xor '],
    '(1, 2), 3; say 9'                => ['constant integer 3' => '(1, 2), '],
    '1 ?? 2 !! 3 if 1; say 9'         => ['constant integer 2' => '1 ?? ', 'constant integer 3' => '1 ?? 2 !! '],
    'my $z = 3; $z = 4, 5; say 9'     => ['constant integer 5' => 'my $z = 3; $z = 4, '],
    'my $z = 3; $z = 4 and 5; say 9'  => ['constant integer 5' => 'my $z = 3; $z = 4 and '],
    'my @a = 1, 2 and 3, 4; say 9'    => ['constant integer 3' => 'my @a = 1, 2 and ',
                                         'constant integer 4' => 'my @a = 1, 2 and 3, '],
    '1 and 2 for ^1'                => ['constant integer 2' => '1 and '],
    # The last operator of a list-associative infix is pointed at (#24144).
    '1 | 2 | 3; say 9'                => ['1 | 2 | 3' => '1 | 2 '],
    '1 | 2 & 3; say 9'                => ['1 | 2 & 3' => '1 '],
    '1 X 2 X 3; say 9'                => ['1 X 2 X 3' => '1 X 2 '],
    '1 Zmax 2; say 9'                 => ['1 Zmax 2' => '1 '],
    '1 max 2; say 9'                  => ['1 max 2' => '1 '],
    '1 Rmax 2; say 9'                 => ['1 Rmax 2' => '1 '],
    '1 minmax 2; say 9'               => ['1 minmax 2' => '1 '],
    '1 (|) 2 (&) 3; say 9'            => ['1 (|) 2 (&) 3' => '1 '],
    '1 [|] 2; say 9'                  => ['1 [|] 2' => '1 '],
    '1 [X+] 2; say 9'                 => ['1 [X+] 2' => '1 '],
    '1 + 2 + 3; say 9'                => ['1 + 2 + 3' => ''],
    'my $a; $$a; say 9'               => ['$$a' => 'my $a; '],
    'my $a; %$a; say 9'               => ['%$a' => 'my $a; '],
    'my $a; $@$a; say 9'              => ['$@$a' => 'my $a; '],
;

plan +@cases;

for @cases -> (:key($code), :value(@want)) {
    my $proc = run $*EXECUTABLE, '-c', '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    my @got = $err.comb(/ 'Useless use of ' \N+ \n \N+ \n \N+ /).map: {
        my @lines = .lines;
        @lines[0].subst('Useless use of ').subst(' in sink context').trim
            => @lines[2].subst(/^ .*? '------> ' /).subst('<BOL>').subst(/ '<HERE>' .* /)
    };
    is-deeply @got.List, @want.List, $code;
}

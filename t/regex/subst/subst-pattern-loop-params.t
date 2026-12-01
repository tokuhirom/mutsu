use Test;

# A substitution pattern that interpolates a lexical (`s:g/$from/$to/`) is
# resolved by name when the substitution runs. A lexical named only by the
# pattern, such as a `for ... -> $from, $to` parameter, must be visible to
# it (#19825, #19826, #19827). Expected values are rakudo's.

plan 8;

sub swap-pairs(Str $text is copy, %map --> Str) {
    for %map.kv -> $from, $to { $text ~~ s:g/$from/$to/ }
    $text
}
is swap-pairs("xлеб", %( x => 'х' )), 'хлеб', 'Latin x to Cyrillic х through loop params';
is swap-pairs("хлеб", %( 'х' => 'x' )), 'xлеб', 'Cyrillic х to Latin x through loop params';
is swap-pairs("box", %( o => '0' )), 'b0x', 'ASCII through loop params';

sub angle(Str $t is copy) { for <o 0> -> $f, $g { $t ~~ s:g/$f/<$g>/ }; $t }
is angle("box"), 'b<0>x', 'a replacement with text around the interpolation';

sub block-repl(Str $t is copy) { for <é e> -> $f, $g { $t ~~ s:g/$f/{$g}/ }; $t }
is block-repl("café é"), 'cafe e', 'a closure replacement, non-ASCII pattern';

sub non-destructive(Str $t) { my @r; for <a ä> -> $f, $g { @r.push: $t.subst(/$f/, $g, :g) }; @r.join('|') }
is non-destructive("banana"), 'bänänä', '.subst with an interpolating regex in a loop';

sub nondestr-op(Str $t) { my $r; for <a ä> -> $f, $g { $r = S:g/$f/$g/ given $t }; $r }
is nondestr-op("banana"), 'bänänä', 'S/// with loop params';

my $top = "xлеб";
my $from = "x";
$top ~~ s:g/$from/х/;
is $top, 'хлеб', 'a top-level pattern variable';

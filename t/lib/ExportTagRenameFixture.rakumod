unit module ExportTagRenameFixture;
my constant TB_X is export(:k) = 1;
our constant TB_Y is export(:k) = 3;
sub tb-f() is export(:k) { 2 }

# The Termbox idiom: republish every export under a shortened name.
our @all-keys = EXPORT::ALL::.keys.sort;
for EXPORT::ALL::.kv -> $k, $v {
    OUR::{ S/ ^ ('&'?) [ 'tb-' | 'TB_' ] /$0/ given $k } = $v;
}
OUR::<Q> = 5;

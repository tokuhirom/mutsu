# A sub taken as a code object stores into the variable it names, also right
# after a `temp` of another module put one of the same name into reach.
use lib $?FILE.IO.parent(2).add('lib-file-scalars').absolute;
use TempClash;
use TempOwner;

my @expected = <
F-/1 F-+/1 F-+/1 F-+./2 F-+./2 F-+./3 F-+./4 F-+./6 F-+./50 F-+./30 F-+./29 F-+./29 F-+./29
F-+./29 F-+.b/30 F-+.b12/33 F-+.b12i/34 F-/1 F-+/1 F-+/1 F-+./2 F-+./2 F-+./3 F-+./4 F-+./6
F-+./50 F-+./30 F-+./29 F-+./29 F-+./29 F-+./29 F-+.b/30 F-+.b12/33 F-+.b12i/34 F-/1 F-+/1
F-+/1 F-+./2 F-+./2 F-+./3 F-+./4 F-+./6 F-+./50 F-+./30 F-+./29 F-+./29 F-+./29 F-+./29
F-+.b/30 F-+.b12/33 F-+.b12i/34 F-/1 F-+/1 F-+/1 F-+./2 F-+./2 F-+./3 F-+./4 F-+./6 F-+./50
F-+./30 F-+./29 F-+./29 F-+./29 F-+./29 F-+.b/30 F-+.b12/33 F-+.b12i/34 F-/1 F-+/1 F-+/1 F-+./2
F-+./2 F-+./3 F-+./4 F-+./6 F-+./50 F-+./30 F-+./29 F-+./29 F-+./29 F-+./29 F-+.b/30 F-+.b12/33
F-+.b12i/34 F-+.b12i-/34 F-+.b12i-+/34 F-+.b12i-+/34 F-+.b12i-+./35 F-+.B12I-+./35
F-+.B12I-+./36 F-+.B12I-+./37 F-+.B12I-+./39 F-+.B12I-+./50 F-+.B12I-+./30 F-+.B12I-+./29
F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+.b/30 F-+.B12I-+.b12/33
F-+.B12I-+.b12i/34 F-+.b12i-/34 F-+.b12i-+/34 F-+.b12i-+/34 F-+.b12i-+./35 F-+.B12I-+./35
F-+.B12I-+./36 F-+.B12I-+./37 F-+.B12I-+./39 F-+.B12I-+./50 F-+.B12I-+./30 F-+.B12I-+./29
F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+.b/30 F-+.B12I-+.b12/33
F-+.B12I-+.b12i/34 F-+.b12i-/34 F-+.b12i-+/34 F-+.b12i-+/34 F-+.b12i-+./35 F-+.B12I-+./35
F-+.B12I-+./36 F-+.B12I-+./37 F-+.B12I-+./39 F-+.B12I-+./50 F-+.B12I-+./30 F-+.B12I-+./29
F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+.b/30 F-+.B12I-+.b12/33
F-+.B12I-+.b12i/34 F-+.b12i-/34 F-+.b12i-+/34 F-+.b12i-+/34 F-+.b12i-+./35 F-+.B12I-+./35
F-+.B12I-+./36 F-+.B12I-+./37 F-+.B12I-+./39 F-+.B12I-+./50 F-+.B12I-+./30 F-+.B12I-+./29
F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+.b/30 F-+.B12I-+.b12/33
F-+.B12I-+.b12i/34 F-+.b12i-/34 F-+.b12i-+/34 F-+.b12i-+/34 F-+.b12i-+./35 F-+.B12I-+./35
F-+.B12I-+./36 F-+.B12I-+./37 F-+.B12I-+./39 F-+.B12I-+./50 F-+.B12I-+./30 F-+.B12I-+./29
F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+./29 F-+.B12I-+.b/30 F-+.B12I-+.b12/33
F-+.B12I-+.b12i/34 F-+.B12I-+.b12i-/34 F-+.B12I-+.b12i-+/34 F-+.B12I-+.b12i-+/34
F-+.B12I-+.b12i-+./35 F-+.B12I-+.B12I-+./35 F-+.B12I-+.B12I-+./36 F-+.B12I-+.B12I-+./37
F-+.B12I-+.B12I-+./39 F-+.B12I-+.B12I-+./50 F-+.B12I-+.B12I-+./30 F-+.B12I-+.B12I-+./29
F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+.b/30
F-+.B12I-+.B12I-+.b12/33 F-+.B12I-+.B12I-+.b12i/34 F-+.B12I-+.b12i-/34 F-+.B12I-+.b12i-+/34
F-+.B12I-+.b12i-+/34 F-+.B12I-+.b12i-+./35 F-+.B12I-+.B12I-+./35 F-+.B12I-+.B12I-+./36
F-+.B12I-+.B12I-+./37 F-+.B12I-+.B12I-+./39 F-+.B12I-+.B12I-+./50 F-+.B12I-+.B12I-+./30
F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29
F-+.B12I-+.B12I-+.b/30 F-+.B12I-+.B12I-+.b12/33 F-+.B12I-+.B12I-+.b12i/34 F-+.B12I-+.b12i-/34
F-+.B12I-+.b12i-+/34 F-+.B12I-+.b12i-+/34 F-+.B12I-+.b12i-+./35 F-+.B12I-+.B12I-+./35
F-+.B12I-+.B12I-+./36 F-+.B12I-+.B12I-+./37 F-+.B12I-+.B12I-+./39 F-+.B12I-+.B12I-+./50
F-+.B12I-+.B12I-+./30 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29
F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+.b/30 F-+.B12I-+.B12I-+.b12/33 F-+.B12I-+.B12I-+.b12i/34
F-+.B12I-+.b12i-/34 F-+.B12I-+.b12i-+/34 F-+.B12I-+.b12i-+/34 F-+.B12I-+.b12i-+./35
F-+.B12I-+.B12I-+./35 F-+.B12I-+.B12I-+./36 F-+.B12I-+.B12I-+./37 F-+.B12I-+.B12I-+./39
F-+.B12I-+.B12I-+./50 F-+.B12I-+.B12I-+./30 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29
F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+.b/30 F-+.B12I-+.B12I-+.b12/33
F-+.B12I-+.B12I-+.b12i/34 F-+.B12I-+.b12i-/34 F-+.B12I-+.b12i-+/34 F-+.B12I-+.b12i-+/34
F-+.B12I-+.b12i-+./35 F-+.B12I-+.B12I-+./35 F-+.B12I-+.B12I-+./36 F-+.B12I-+.B12I-+./37
F-+.B12I-+.B12I-+./39 F-+.B12I-+.B12I-+./50 F-+.B12I-+.B12I-+./30 F-+.B12I-+.B12I-+./29
F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+./29 F-+.B12I-+.B12I-+.b/30
F-+.B12I-+.B12I-+.b12/33 F-+.B12I-+.B12I-+.b12i/34
>;

say "1..{@expected + 1}";
my $test = 0;
for ^3 -> $round {
    for &TempClash::our-set, &TempClash::our-cat, &TempClash::our-sub, &TempClash::our-list,
        &TempClash::our-meth, &TempClash::our-post, &TempClash::our-pre,
        &TempClash::our-add, &TempClash::our-num, &TempClash::our-min,
        &TempClash::our-dec, &TempClash::our-or, &TempClash::our-dor, &TempClash::our-swp,
        &TempClash::our-blk, &TempClash::our-map, &TempClash::our-iff,
        &TempClash::file-set, &TempClash::file-cat, &TempClash::file-sub,
        &TempClash::file-list, &TempClash::file-meth, &TempClash::file-post,
        &TempClash::file-pre, &TempClash::file-add, &TempClash::file-num,
        &TempClash::file-min, &TempClash::file-dec, &TempClash::file-or,
        &TempClash::file-dor, &TempClash::file-swp, &TempClash::file-blk,
        &TempClash::file-map, &TempClash::file-iff, &TempClash::Pkg::pkg-set,
        &TempClash::Pkg::pkg-cat, &TempClash::Pkg::pkg-sub, &TempClash::Pkg::pkg-list,
        &TempClash::Pkg::pkg-meth, &TempClash::Pkg::pkg-post, &TempClash::Pkg::pkg-pre,
        &TempClash::Pkg::pkg-add, &TempClash::Pkg::pkg-num, &TempClash::Pkg::pkg-min,
        &TempClash::Pkg::pkg-dec, &TempClash::Pkg::pkg-or, &TempClash::Pkg::pkg-dor,
        &TempClash::Pkg::pkg-swp, &TempClash::Pkg::pkg-blk, &TempClash::Pkg::pkg-map,
        &TempClash::Pkg::pkg-iff, &TempClash::Opk::opk-set, &TempClash::Opk::opk-cat,
        &TempClash::Opk::opk-sub, &TempClash::Opk::opk-list, &TempClash::Opk::opk-meth,
        &TempClash::Opk::opk-post, &TempClash::Opk::opk-pre, &TempClash::Opk::opk-add,
        &TempClash::Opk::opk-num, &TempClash::Opk::opk-min, &TempClash::Opk::opk-dec,
        &TempClash::Opk::opk-or, &TempClash::Opk::opk-dor, &TempClash::Opk::opk-swp,
        &TempClash::Opk::opk-blk, &TempClash::Opk::opk-map, &TempClash::Opk::opk-iff,
        &TempClash::Cls::cls-set, &TempClash::Cls::cls-cat, &TempClash::Cls::cls-sub,
        &TempClash::Cls::cls-list, &TempClash::Cls::cls-meth, &TempClash::Cls::cls-post,
        &TempClash::Cls::cls-pre, &TempClash::Cls::cls-add, &TempClash::Cls::cls-num,
        &TempClash::Cls::cls-min, &TempClash::Cls::cls-dec, &TempClash::Cls::cls-or,
        &TempClash::Cls::cls-dor, &TempClash::Cls::cls-swp, &TempClash::Cls::cls-blk,
        &TempClash::Cls::cls-map, &TempClash::Cls::cls-iff -> &store {
        my $got = store().subst(' ', '/');
        my $other = with-temp();
        my $ok = $got eq @expected[$test] && $other eq '5 5 7 7';
        say "{$ok ?? 'ok' !! 'not ok'} {++$test} - {&store.name}, round $round";
        say "# got $got, expected @expected[$test - 1]; the other module's: $other" unless $ok;
    }
}
my $left = bump();
say "{$left eq '2 1000 3 2000' ?? 'ok' !! 'not ok'} {++$test} - the other module keeps its own";
say "# got $left" unless $left eq '2 1000 3 2000';

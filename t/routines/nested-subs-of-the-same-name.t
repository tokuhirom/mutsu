use Test;

# Two blocks of a routine that each declare a `my sub k`: a call runs with the
# variables of the block that declared the `k` it names (#23855).

plan 10;

sub a {
    my $r = '';
    for ^2 -> $i {
        if $i { my $v = 5; my sub k { $v += 1; $v }; $r ~= k() ~ $v }
        else { my $v = 7; my sub k { $v -= 1; $v }; $r ~= k() ~ $v }
    }
    $r
}
sub e { my @o; for ^4 -> $i { if $i % 2 { my @v = $i; my %h; my $s = "a"; my sub k { @v.push: 1; %h<x>++; $s ~= 'b'; @v.elems }; @o.push: k(), %h<x>, $s; k(); @o.push: "@v[]" } else { my @v = 5,6; my %h; my $s = "c"; my sub k { @v.push: 2; %h<y>++; $s ~= 'd'; @v.elems }; @o.push: k(), %h<y>, $s; k(); @o.push: "@v[]" } }; @o.join(',') }
sub f { my @f; for ^4 -> $i { if $i % 2 { my $v = $i; my sub k { $v++ }; @f.push: { k() } } else { my $v = $i * 10; my sub k { $v-- }; @f.push: { k() } } }; (@f.map({ .() }), @f.reverse.map({ .() })).gist }
sub g { my $r = ''; my $v = 1; my sub k { $v++ }; for ^3 -> $i { my $v = 'i' ~ $i; my sub k2 { k() ~ $v }; { my sub k { $v ~= 'x' }; k(); $r ~= k2() } }; $r ~ k() }
sub h($d) { my $r = ''; for ^2 -> $i { if $i { my $v = "a$d"; my sub k { $r ~= $v; h($d - 1) if $d; $r ~= $v }; k() } else { my $v = "b$d"; my sub k { $r ~= $v; $r ~= h($d - 1) if $d; $v }; k() } }; $r }

is a(), '6666', 'the branches of an if in a loop';
is e(), '3,1,cd,5 6 2 2,2,1,ab,1 1 1,3,1,cd,5 6 2 2,2,1,ab,3 1 1', 'arrays, hashes and strings';
is f(), '((0 1 20 3) (4 19 2 -1))', 'closures that call them';
is g(), '1i0x2i1x3i2x4', 'a nested one shadows an outer one';
is h(2), 'b2b1b0a0a0a1a1a2a2', 'recursion through both';
is a(), '6666', 'the branches of an if in a loop, again';
is e(), '3,1,cd,5 6 2 2,2,1,ab,1 1 1,3,1,cd,5 6 2 2,2,1,ab,3 1 1', 'arrays, hashes and strings, again';
is f(), '((0 1 20 3) (4 19 2 -1))', 'closures that call them, again';
is g(), '1i0x2i1x3i2x4', 'a nested one shadows an outer one, again';
is h(2), 'b2b1b0a0a0a1a1a2a2', 'recursion through both, again';

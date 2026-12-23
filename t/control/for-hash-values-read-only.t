use Test;

# A loop that only reads `%h.values` takes the values and leaves the hash's
# elements unpromoted (#22888); a view that is written through still aliases.

plan 13;

my %h = a => 1, b => 2, c => 3;

sub stats(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err,
        :env(%*ENV, MUTSU_VM_STATS => 1);
    my $err = $proc.err.slurp(:close);
    $proc.out.slurp(:close);
    $err
}

{
    my $sum = 0;
    for %h.values { $sum += $_ }
    is $sum, 6, 'topic loop';
}
{
    my $sum = 0;
    for %h.values -> $v { $sum += $v }
    is $sum, 6, 'readonly parameter loop';
}
{
    my %int of Int = x => 4, y => 5;
    my $sum = 0;
    for %int.values { $sum += $_ }
    is $sum, 9, 'typed hash';
}
{
    my %m is Map = x => 4, y => 5;
    my $sum = 0;
    for %m.values { $sum += $_ }
    is $sum, 9, 'Map';
}
{
    my %bound;
    my $x = 1;
    %bound<x> := $x;
    $x = 7;
    my $sum = 0;
    for %bound.values { $sum += $_ }
    is $sum, 7, 'an element bound to a variable reads its current value';
}
{
    my %n = l => [1, 2], m => [3, 4];
    my $n = 0;
    for %n.values { $n++ }
    is $n, 2, 'array values stay one item each';
}
{
    my @a = 1, 2, 3;
    my $sum = 0;
    for @a.values { $sum += $_ }
    is $sum, 6, 'an array receiver';
}
{
    my %e = a => 1, b => 2;
    my $sum = 0;
    for ^2 { for %e.values { $sum += $_ } }
    for %e.values { $_ *= 10 }
    is-deeply %e.sort.list, (a => 10, b => 20), 'a writing loop after reading loops';
    for %e.values { $sum += $_ }
    is $sum, 36, 'a reading loop after a writing one';
}
{
    class C { has %.h }
    my $o = C.new(h => { a => 1, b => 2 });
    my %e = x => 1;
    my $sum = 0;
    for %e.values { $sum += $_ }
    for $o.h.values { $_++ }
    is-deeply $o.h.sort.list, (a => 2, b => 3),
        'a view on an attribute still aliases after a reading loop';
}
{
    class V { has $.values = (1, 2, 3) }
    my %s = a => 1;
    my $v = V.new;
    my $n = 0;
    for $v.values { $n++ }
    for %s.values { $_ = 9 }
    is %s<a>, 9, 'a user .values does not leave the read request behind';
}

if $*RAKU.compiler.name eq 'mutsu' {
    my $code = 'my %h = (^50).map({ "k$_" => $_ }); my $s = 0; ';
    my $read = stats($code ~ 'for %h.values { $s += $_ }; say $s');
    ok $read.contains('view-lane-read='), 'the reading loop takes the plain values';
    my $write = stats($code ~ 'for %h.values { $_++ }; say $s');
    nok $write.contains('view-lane-read='), 'the writing loop does not';
}
else {
    skip 'mutsu statistics', 2;
}

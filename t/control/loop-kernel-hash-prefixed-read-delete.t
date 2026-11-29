use Test;

# `%h{"key-$i"}` reads and `%h{...}:delete` in a counted loop may run in a
# loop kernel. Every shape must leave what the generic loop leaves, including
# the ones a kernel must refuse.

plan 12;

sub filled(Int $n) { my %h; %h{"key-$_"} = $_ for 1..$n; %h }

sub sum-read() {
    my %h = filled(5000);
    my $c = 0;
    for 1..5000 -> $i { $c += %h{"key-$i"} }
    $c
}
is sum-read(), 12502500, 'prefixed Int reads';

sub num-read() {
    my %h;
    %h{"n$_"} = $_ / 2e0 for ^3000;
    my $c = 0e0;
    for ^3000 -> $i { $c += %h{"n$i"} }
    $c
}
is num-read(), 2249250e0, 'prefixed Num reads';

sub missing-read() {
    my %h = filled(10);
    my $c = 0;
    for 1..3000 -> $i { $c += %h{"key-$i"} // 0 }
    $c
}
is missing-read(), 55, 'absent keys';

sub long-prefix() {
    my $p = 'x' x 80;
    my %h;
    %h{"$p$_"} = 1 for ^2000;
    my $c = 0;
    for ^2000 -> $i { $c += %h{"$p$i"} }
    $c
}
is long-prefix(), 2000, 'a prefix longer than the stack buffer';

sub unicode-prefix() {
    my %h;
    %h{"ключ$_"} = $_ for ^2000;
    my $c = 0;
    for ^2000 -> $i { $c += %h{"ключ$i"} }
    $c
}
is unicode-prefix(), 1999000, 'a non-ASCII prefix';

sub deletes() {
    my %h = filled(6000);
    for 1..3000 -> $i { %h{"key-$i"}:delete }
    %h.elems ~ ' ' ~ (%h<key-3000>:exists) ~ ' ' ~ (%h<key-3001>:exists)
}
is deletes(), '3000 False True', 'prefixed deletes';

sub int-deletes() {
    my %h;
    %h{$_} = $_ for ^4000;
    for ^2000 -> $i { %h{$i}:delete }
    %h.elems
}
is int-deletes(), 2000, 'Int-keyed deletes';

sub absent-deletes() {
    my %h = filled(10);
    for 100..3000 -> $i { %h{"key-$i"}:delete }
    %h.elems
}
is absent-deletes(), 10, 'deleting absent keys';

sub defaulted() {
    my %h is default(7);
    %h{"key-$_"} = $_ for 1..3000;
    for 1..3000 -> $i { %h{"key-$i"}:delete }
    %h.elems ~ ' ' ~ %h<key-1>
}
is defaulted(), '0 7', 'a defaulted hash';

sub bound() {
    my %h = filled(3000);
    my $x = 5;
    %h<key-7> := $x;
    for 1..3000 -> $i { %h{"key-$i"}:delete }
    %h.elems ~ ' ' ~ $x
}
is bound(), '0 5', 'a bound element is deleted, its variable untouched';

sub typed() {
    my Int %h;
    %h{"key-$_"} = $_ for 1..3000;
    my $c = 0;
    for 1..3000 -> $i { $c += %h{"key-$i"} }
    $c
}
is typed(), 4501500, 'a typed hash';

sub read-and-delete() {
    my %h = filled(3000);
    my $c = 0;
    for 1..3000 -> $i { $c += %h{"key-$i"}; %h{"key-$i"}:delete }
    $c ~ ' ' ~ %h.elems
}
is read-and-delete(), '4501500 0', 'reading and deleting the same hash';

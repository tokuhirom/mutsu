use Test;

# `$q := $v` binds the `$v` of the scope it is written in, although a routine
# keeps an outer variable of the same name in a container.

plan 14;

my $v = 'outer';
sub outer { $v }

my $q;
{ my $v = 5; $q := $v }
is $q, 5, 'in a bare block';
if 1 { my $v = 6; $q := $v }
is $q, 6, 'in an if';
for 1..2 -> $i { my $v = $i; $v += 100; $q := $v }
is $q, 102, 'in a loop';

{
    my $v = 5;
    my $alias := $v;
    $alias = 7;
    is $v, 7, 'the alias writes the inner variable';
    $v = 8;
    is $alias, 8, 'and sees its writes';
    is outer(), 'outer', 'the routine still reads the outer variable';
}
is $v, 'outer', 'which has not changed';

my @seen;
for 1..2 -> $i { my $v = "it$i"; LAST { @seen.push: $v } }
is @seen, 'it2', 'LAST sees the variable of the last iteration';
for 1..5 -> $i { my $v = "it$i"; last if $i == 3; LAST { @seen.push: $v } }
is @seen, 'it2 it3', 'also after last';
is outer(), 'outer', 'the outer variable is untouched';

$v = 'new';
is outer(), 'new', 'and is still the one the routine reads';
{ my $w := $v; $w = 'bound'; is outer(), 'bound', 'a bind to the outer variable itself' }

{
    my $w = 'outer';
    my $alias;
    for 1..2 -> $i { my $w = "it$i"; $alias := $w }
    if 1 { my $w := $alias; { is $w, 'it2', 'a bind through the alias of a variable out of scope' } }
    if 1 { my @a = 1, 2; { @a.push: 3 } }
    is $w, 'outer', 'later blocks do not write it to the outer variable';
}

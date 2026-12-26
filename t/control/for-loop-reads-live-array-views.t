use Test;

# A loop over a view of an Array reads the Array as it runs, and hands out the
# containers of its elements.

plan 25;

{
    my @a = 1, 2, 3; my @seen;
    for @a.values { @a.push(9) if @a < 6; @seen.push($_) }
    is @seen.join(','), '1,2,3,9,9,9', '.values shows what the body pushed';
}
{
    my @a = 1, 2, 3; my @seen;
    for @a.kv -> $k, $v { @a.push(9) if @a < 5; @seen.push("$k=$v") }
    is @seen.join(','), '0=1,1=2,2=3,3=9,4=9', '.kv shows what the body pushed';
}
{
    my @a = 1, 2, 3; my @seen;
    for @a.pairs { @a.push(9) if @a < 5; @seen.push(.key ~ '=' ~ .value) }
    is @seen.join(','), '0=1,1=2,2=3,3=9,4=9', '.pairs shows what the body pushed';
}
{
    my @a = 1, 2, 3; my @seen;
    for @a.antipairs { @a.push(9) if @a < 5; @seen.push(.key ~ '=' ~ .value) }
    is @seen.join(','), '1=0,2=1,3=2,9=3,9=4', '.antipairs shows what the body pushed';
}
{
    my @a = 1, 2, 3, 4; my @seen;
    for @a.rotor(2) { @a.append(8, 9) if @a < 8; @seen.push(.join('-')) }
    is @seen.join(','), '1-2,3-4,8-9,8-9', '.rotor shows what the body pushed';
}
{
    my @a = 1, 2, 3; my @seen;
    for @a.values { last if @seen > 1; @a.push(9); @seen.push($_) }
    is @seen.join(','), '1,2', 'last ends a loop over a growing array';
    is @a.elems, 5, '... after two pushes';
}
{
    my @a = 1, 2, 3; my @seen;
    for (1, 2).values { @a.push(9); @seen.push($_) }
    is @seen.join(','), '1,2', 'a push to another array does not matter';
}
{
    my @a = 1, 2, 3; for @a.kv { $_ = 5 if $++ % 2 }
    is @a.join(','), '5,5,5', 'the topic of a loop over @a.kv is the container of an element';
}
{
    my @a = 1, 2, 3; for @a.kv { @a.push(9) if @a < 6 }
    is @a.join(','), '1,2,3,9,9,9', 'a loop over @a.kv leaves the elements alone';
}
{
    my %h = a => 1; for %h.kv { $_ = 5 if $++ % 2 }
    is %h<a>, 5, 'the topic of a loop over %h.kv is the container of a value';
    is %h.keys.join(','), 'a', '... and the key stays';
}
{
    my %h = a => 1; for %h.kv -> \k, \v { v++ }
    is %h<a>, 2, 'a sigilless parameter writes the value of %h.kv';
}
{
    my @a = 1, 2, 3; @a.kv.map(-> $k, $v is rw { $v = $k }).eager;
    is @a.join(','), '0,1,2', '.kv.map writes the elements';
}
{
    my @a = 1, 2, 3; for @a.kv { my $x := $_; $x = 9 if $++ % 2 }
    is @a.join(','), '9,9,9', 'a name bound to the topic of @a.kv writes the element';
}
{
    my @a = 1, 2, 3; my @c = @a.kv; @a[0] = 7;
    is @c.join(','), '0,1,1,2,2,3', 'an array assigned from .kv holds copies';
}
{
    my $x = 5; $x.list.map({ $_++ }).eager;
    is $x, 6, '$x.list of a number holds the container of $x';
}
{
    my $x = 5; for $x.list { $_ = 7 }
    is $x, 7, 'a loop over $x.list writes $x';
}
{
    my $x = 'a'; my @c = $x.list; $x = 'b';
    is @c[0], 'a', 'an array assigned from $x.list holds a copy';
}
{
    my $x = 5;
    is $x.list.elems, 1, '$x.list of a number has one element';
    is $x.list.raku, '(5,)', '... and shows the number';
}
{
    my $x = [1, 2]; $x.list.map({ $_++ }).eager;
    is $x.join(','), '2,3', '$x.list of an array is its elements';
}
{
    my $x = 'a'; my $l = @$x; $x = 'b';
    is $l.join, 'a', '@$x lists the value of $x';
}
{
    my $x = 'a'; $x = map { .uc }, @$x;
    is $x.join, 'A', 'a lazy map over @$x can be assigned to $x';
}
{
    my $x = 'a'; my $l = $x.list; $x = 'b';
    is $l.join, 'b', '$x.list lists the variable';
}

use Test;

# A hyper method call and a destructuring read an array or a hash that other
# threads restructure from a copy made under the container's lock.
# Unsynchronized concurrent mutation has no defined answer in Raku, so the last
# test pins mutsu's guarantee, not a Raku one: every round finishes, with no
# panic and no corrupted heap.

plan 19;

sub two-first(@a)   { my ($x, $y) = @a; $y }
sub names(@a)       { @a>>.WHICH.elems }
sub nested(\n)      { my @r = n>>.succ; @r.elems }
sub called(@a)      { @a>>.&{ $_ }.elems }
sub nest-called(\n) { n>>.&{ $_ }.elems }
sub itemized($a)    { $a>>.succ.elems }
sub hash-of(%h)     { %h>>.succ.elems }

{
    my @a = 1, 2, 3;
    is two-first(@a), 2, 'a destructuring';
    is (names(@a), called(@a), itemized(@a)), (3, 3, 3), 'hyper calls on an array';
    is (nested((@a, @a)), nest-called((@a, @a))), (2, 2), 'hyper calls on nested arrays';
    is hash-of({ a => 1, b => 2 }), 2, 'a hyper call on a hash';
}

# With a second thread around, a step still reaches the container.
await start {
    my @a = 1, 2, 3;
    @a>>++;
    is @a, (2, 3, 4), '>>++ on an array';
    my $n = [[1, 2], [3, 4]];
    $n>>++;
    is $n, [[2, 3], [4, 5]], '>>++ on nested arrays';
    my %h = a => 1, b => 2;
    %h>>++;
    is %h<a b>, (2, 3), '>>++ on a hash';
    @a>>.=succ;
    is @a, (3, 4, 5), '>>.=succ on an array';
    @a>>.&{ $_++ };
    is @a, (4, 5, 6), '>>.&{ $_++ } on an array';
    @a >>+=>> 1;
    is @a, (5, 6, 7), '>>+=>> on an array';
    $n>>.=succ;
    is $n, [[3, 4], [5, 6]], '>>.=succ on nested arrays';
    $n>>.&{ $_++ };
    is $n, [[4, 5], [6, 7]], '>>.&{ $_++ } on nested arrays';
    %h>>.=succ;
    is %h<a b>, (3, 4), '>>.=succ on a hash';
    %h>>.&{ $_++ };
    is %h<a b>, (4, 5), '>>.&{ $_++ } on a hash';
    my int @i = 1, 2, 3;
    @i>>.=succ;
    @i >>+=>> 1;
    is @i, (3, 4, 5), '>>.=succ and >>+=>> on a native array';
    my $unread = @a.map(* + 1);
    @a>>.=succ;
    is $unread, (7, 8, 9), 'an unread Seq sees >>.=succ';
}

for ^5 {
    my %h = (^20).map({ "k$_" => 1 });
    my @a = ^20;
    my $n = (@a, @a);
    await (^6).map: -> $i {
        start {
            for ^80 -> $k {
                if $i == 0    { %h{"n$k"} = 1; %h{"n$k"}:delete }
                elsif $i == 1 { @a.push($k); @a.pop }
                elsif $i == 2 { @a.unshift($k); @a.shift }
                elsif $i == 3 { @a.append(1, 2); @a.splice(0, 2) }
                else {
                    two-first(@a); names(@a); nested($n); called(@a);
                    nest-called($n); itemized(@a); hash-of(%h);
                }
            }
        }
    }
}
pass 'readers and writers on six threads finish';

# The same for the forms that store into the container.
sub restructure-beside(@a, &stores) {
    await (^6).map: -> $i {
        start {
            for ^60 -> $k {
                if $i == 1    { @a.push($k); @a.pop }
                elsif $i == 2 { @a.unshift($k); @a.shift }
                elsif $i == 3 { @a.append(1, 2); @a.splice(0, 2) }
                else          { stores() }
            }
        }
    }
}
for ^4 {
    my @a = ^20;
    restructure-beside(@a, { @a>>.=succ });
    restructure-beside(@a, { @a>>.&{ $_++ } });
    restructure-beside(@a, { @a >>+=>> 1 });
}
pass 'stores into an array on six threads finish';
for ^4 {
    my int @a = ^20;
    restructure-beside(@a, { @a>>.=succ });
    restructure-beside(@a, { @a >>+=>> 1 });
}
pass 'stores into a native array on six threads finish';

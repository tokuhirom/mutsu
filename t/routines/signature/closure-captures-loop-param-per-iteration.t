use Test;

# A closure created in a `for` iteration captures that iteration's readonly
# loop parameter; mutsu may freeze the value instead of reading the name back
# later (#19406). Every way the binding could differ must answer as before:
# several iterations' closures called after the loop, `start` blocks, a nested
# closure, a same-named variable elsewhere in the code, a parameter that is
# `is copy`/`is rw`/rebound, one returned as a container, and a CATCH in the
# body.

plan 12;

{
    my @subs;
    for ^4 -> $t { @subs.push: { $t * 10 } }
    is @subs.map({ $_() }).join(','), '0,10,20,30', 'closures from every iteration, called after the loop';
}

{
    my @backing = 0 xx 8;
    my @slots := @backing;
    my @p;
    for ^4 -> $t {
        @p.push: start { for ^100 -> $i { @slots[$t * 2 + ($i +& 1)] = $t * 1000 + $i }; $t + 0 }
    }
    is (await @p).join(','), '0,1,2,3', 'start blocks see their own iteration';
    is @slots.join(','), '98,99,1098,1099,2098,2099,3098,3099', 'and store with it';
}

{
    my @subs;
    for <a b c> -> $t { @subs.push: { -> { $t ~ $t }() } }
    is @subs.map({ $_() }).join(','), 'aa,bb,cc', 'a nested closure';
}

{
    my @subs;
    for ^2 -> $t { @subs.push: { $t } }
    my $t = 'late';
    my $f = { $t };
    $t = 'later';
    is $f(), 'later', 'a same-named variable of the code still tracks its writes';
    is @subs.map({ $_() }).join(','), '0,1', 'while the loop closures keep their values';
}

{
    my @subs;
    for ^3 -> $t is copy { $t *= 2; @subs.push: { $t }; $t += 1 }
    is @subs.map({ $_() }).join(','), '1,3,5', 'an is copy parameter is captured as a variable';
}

{
    my @a = 1, 2, 3;
    my @subs;
    for @a -> $t is rw { @subs.push: { $t }; $t = $t * 100 }
    is @subs.map({ $_() }).join(','), '100,200,300', 'an is rw parameter tracks its element';
}

{
    my @subs;
    for ^3 -> $t { my $x := $t; @subs.push: { $x + $t } }
    is @subs.map({ $_() }).join(','), '0,2,4', 'a parameter bound to another name';
}

{
    my @c = do for ^3 -> $t { start { $t } };
    is (await @c).join(','), '0,1,2', 'a start block returning the parameter itself';
}

{
    my @subs;
    for ^3 -> $t {
        @subs.push: { $t };
        die "boom $t" if $t == 1;
        CATCH { default { @subs.push: { "caught $t" } } }
    }
    is @subs.map({ $_() }).join(','), '0,1,caught 1,2', 'a CATCH in the body';
}

{
    my %seen;
    for <x y> -> $k { for ^2 -> $v { %seen{"$k$v"} = { "$k:$v" } } }
    is %seen.keys.sort.map({ %seen{$_}() }).join(','), 'x:0,x:1,y:0,y:1', 'nested loops';
}

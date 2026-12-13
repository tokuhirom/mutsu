use Test;

# A collecting `for` (`my @l = do for ...`) whose body `take`s inside a gather
# that is consumed lazily suspends at each take and resumes there. The values
# its earlier iterations collected must survive the suspension (#21727); only
# the ones after the last resume used to reach the result.

plan 7;

sub summed { gather { my $acc = [+] do for 0, 1, 0 -> $n { take 'a'; $n }; take "acc=$acc" } }
is-deeply (my @ = summed).List, <a a a acc=1>, 'eager: the do-for sum is right';
my @lazy; @lazy.push($_) for summed;
is-deeply @lazy.List, <a a a acc=1>, 'lazy: the do-for sum survives the takes';

sub listed { gather { my @l = do for ^3 -> $n { take 'a'; $n * 10 }; take "l=@l[]" } }
my @r; @r.push($_) for listed;
is @r[*-1], 'l=0 10 20', 'lazy: every iteration value is collected over a range';

sub nested {
    gather {
        my @l = do for 1, 2 -> $x {
            my @in = do for 1, 2 -> $y { take "$x$y"; $x * $y };
            @in.sum
        };
        take "l=@l[]";
    }
}
my @n; @n.push($_) for nested;
is-deeply @n.List, ('11', '12', '21', '22', 'l=3 6'), 'lazy: nested collecting loops keep both levels';

sub topic { gather { my @l = do for <x y z> { take $_; .uc }; take "l=@l[]" } }
is-deeply topic[^4], ('x', 'y', 'z', 'l=X Y Z'), 'a bounded pull resumes the collection too';

# A sink loop after a suspended collecting one does not inherit its values.
sub after { gather { my @l = do for 1, 2 { take $_; $_ }; my @m = do for 7, 8 { $_ }; take "m=@m[]" } }
my @a; @a.push($_) for after;
is @a[*-1], 'm=7 8', 'a later collecting loop starts empty';

sub sinkfirst { gather { for 1, 2 { take $_ }; my @m = do for 5, 6 { $_ }; take "m=@m[]" } }
my @s; @s.push($_) for sinkfirst;
is @s[*-1], 'm=5 6', 'a collecting loop after a suspended sink loop starts empty';

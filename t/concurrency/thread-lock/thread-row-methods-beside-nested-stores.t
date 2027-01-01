use Test;

# A store into a nested element looks at the rows it passes while another thread
# changes one of them by a method: the looks hold the rows' locks (#25996).

plan 6;

sub both-kept(&store, &change) {
    my @p = (^4).map: -> $t {
        start {
            for ^300 -> $i { $t %% 2 ?? store($i) !! change($i) }
            1
        }
    };
    await Promise.anyof(Promise.allof(@p), Promise.in(60));
    @p.grep(*.status eq 'Kept').elems
}

{
    my %h = k => [];
    is both-kept({ %h<k>[$_ % 50] = $_ }, { %h<k>.unshift($_); %h<k>.shift }), 4,
        'unshift and shift beside a store, in a hash';
}
{
    my @a = [[], []];
    is both-kept({ @a[1][$_] = $_ }, { @a[1].push($_); @a[1].pop }), 4,
        'push and pop beside a store, in an array';
}
{
    my %h = k => [];
    is both-kept({ %h<k>[$_] = "v$_" }, { %h<k>.append(1, 2) }), 4, 'append beside a store';
}
{
    my %h = k => { j => [] };
    is both-kept({ %h<k><j>[$_ % 90] = "v$_" }, { %h<k><j>.unshift($_); %h<k><j>.shift }), 4,
        'below two hashes';
}
{
    my @a = [[[], []], []];
    is both-kept({ @a[0][1][$_] = $_ }, { @a[0][1].splice(0, 1) }), 4, 'splice below two arrays';
}
{
    my $r = { k => [[],] };
    is both-kept({ $r<k>[0][$_ % 60] = $_ }, { my $z := $r<k>[0]; $z.push($_); $z.shift }), 4,
        'through a variable bound to the row';
}

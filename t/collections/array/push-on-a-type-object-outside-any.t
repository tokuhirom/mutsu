use Test;

# `push` and its kin on a type object that cannot become an Array.

plan 14;

class M is Mu { }
role R { }
role P { method push($x) { "own $x" } }

for <push append unshift prepend> -> $name {
    my Mu $mu;
    throws-like { $mu."$name"(1) }, X::Method::NotFound, "Mu has no $name";
}
{
    my $m = M;
    throws-like { $m.push(1) }, X::Method::NotFound, 'nor has a class outside Any';
    my %h = a => Mu;
    throws-like { %h<a>.push(1) }, X::Method::NotFound, 'Mu in a hash';
    my @a = Mu,;
    throws-like { @a[0].push(1) }, X::Method::NotFound, 'Mu in an array';
}
{
    my $r = R;
    throws-like { $r.push(1) }, X::Assignment::RO, 'a role in a variable';
    my %h = a => R;
    throws-like { %h<a>.append(1) }, X::Assignment::RO, 'a role in a hash';
    my $p = P;
    is $p.push(1), 'own 1', 'a role with a push of its own';
}
{
    my $any;
    $any.push(1);
    is-deeply $any, [1], 'Any becomes an Array';
    my %h;
    %h<a><b>.push(2);
    is-deeply %h<a><b>, [2], 'a missing element too';
}

"cab" ~~ /(c)(a)(b)/;
is $/.collate.map(~*).join, 'abc', 'a Match collates its captures';
"abc" ~~ /b/;
is $/.collate.elems, 0, 'one without captures is empty';

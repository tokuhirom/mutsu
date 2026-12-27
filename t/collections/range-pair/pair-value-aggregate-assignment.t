use Test;

# A Pair whose value is an Array or a Hash: `$p.value = ...` assigns into it,
# with the checks that `@a = ...` and `%h = ...` run.

plan 11;

{
    my %h = k => 1;
    my $p = (k => %h);
    throws-like { $p.value = 7 }, X::Hash::Store::OddNumber, 'a dangling key is refused';
    throws-like { $p.value = <a b c> }, X::Hash::Store::OddNumber, 'an odd list is refused';
    is-deeply %h, %(k => 1), 'and the hash is as it was';
    is-deeply ($p.value = (a => 2)), %(a => 2), 'the assignment answers the hash';
    is-deeply %h, %(a => 2), 'and stored into it';
}
{
    my Int @a = 1, 2;
    my $p = (k => @a);
    throws-like { $p.value = "x" }, X::TypeCheck::Assignment, 'a typed array checks its elements';
    $p.value = 3, 4;
    is @a, (3, 4), 'and takes a matching list';
}
{
    my Int %h = k => 1;
    my $p = (k => %h);
    throws-like { $p.value = (z => "x") }, X::TypeCheck::Assignment, 'a typed hash checks its values';
    is %h<k>, 1, 'and keeps its own';
}
{
    my %m is Map = k => 1;
    my $p = (k => %m);
    dies-ok { $p.value = (a => 2) }, 'a Map is refused';
    is %m<k>, 1, 'and keeps its entry';
}

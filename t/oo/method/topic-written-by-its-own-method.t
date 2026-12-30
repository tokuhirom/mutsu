use Test;

# A method that writes its invocant, called on the topic, writes the variable
# or the element that the topic is bound to.

plan 14;

{
    my %a = a => 1;
    for %a, 1 { .push("x", 9); last }
    is-deeply %a, {a => 1, x => 9}, '.push on a hash among the items of a loop';
}
{
    my $a = {a => 1};
    for $a, 1 { .append("x", 9); last }
    is-deeply $a, ${a => 1, x => 9}, '.append on a hash held by a scalar';
}
{
    my %h = k => {a => 1};
    for %h.values { .push("x", 9) }
    is-deeply %h<k>, ${a => 1, x => 9}, '.push on a hash held by an entry';
}
{
    my Int %a = a => 1;
    for %a, 1 { .push("x", 9); last }
    is %a<x>, 9, '.push on a typed hash';
    throws-like { for %a, 1 { .push("y", "z"); last } }, X::TypeCheck,
        '... checks the type of the value';
}
{
    my $s = "abc";
    for $s { .subst-mutate("a", "z") }
    is $s, "zbc", '.subst-mutate in a loop over a scalar';
}
{
    my @a = "abc", "b";
    .subst-mutate("b", "z") for @a;
    is-deeply @a, ["azc", "z"], '.subst-mutate in a loop over an array';
}
{
    my %h = k => "abc";
    .subst-mutate("a", "z") for %h.values;
    is %h<k>, "zbc", '.subst-mutate in a loop over the values of a hash';
}
{
    my ($s, $t) = "abc", "aa";
    for $s, $t { .subst-mutate("a", "z") }
    is "$s $t", "zbc za", '.subst-mutate in a loop over two scalars';
}
{
    my $s = "abc";
    .subst-mutate("a", "z") given $s;
    is $s, "zbc", '.subst-mutate under given';
}
{
    my $s = "abc";
    with $s { .subst-mutate("a", "z") }
    is $s, "zbc", '.subst-mutate under with';
}
{
    my $n = 5;
    for $n { .subst-mutate("5", "7") }
    is-deeply $n, "7", '.subst-mutate on a number leaves the Str';
}
{
    my @a = "abc", "b";
    @a.map({ .subst-mutate("a", "z") }).sink;
    is-deeply @a, ["zbc", "b"], '.subst-mutate in the block of a map';
}
{
    dies-ok { for "abc" { .subst-mutate("a", "z") } },
        '.subst-mutate on a literal topic is refused';
}

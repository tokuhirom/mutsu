use Test;

# `%h = ...` STOREs into the Hash `%h` is bound to; it does not bind a new
# one (#19758). Every expected value was checked against rakudo.

plan 5;

{
    my %h = a => 1;
    my $w = %h.WHICH;
    %h = b => 2;
    is %h.WHICH, $w, 'assignment keeps the .WHICH of a % variable';
}

{
    my %h = a => 1;
    my $r := %h;
    %h = b => 2;
    is-deeply $r, {b => 2}, 'a `:=` alias sees the new contents';
}

{
    my %h = a => 1;
    %h = %h, b => 2;
    is-deeply %h.sort.List, (a => 1, b => 2), 'an RHS that reads the target sees its old contents';
}

{
    my Int %t = a => 1;
    my $w = %t.WHICH;
    %t = b => 2;
    is %t.WHICH, $w, 'a typed hash keeps its identity';
    is %t.of.^name, 'Int', '... and its value type';
}

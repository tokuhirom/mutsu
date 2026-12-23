use Test;

# A topicless `else` of `with %h{$k}` leaves nothing behind for the next `with`
# (#23365), and leaving the block does not undo a `:=` of the element (#23376).
plan 4;

my Int %typed = a => 1;
my @seen;
for <missing a missing a> -> $k {
    with %typed{$k} { @seen.push: $_ } else { @seen.push: 'none' }
}
is-deeply @seen, ['none', 1, 'none', 1], 'typed hash elements and else branches';
my $other = "x";
with %typed<missing> { } else { with $other { $_ = "y" } }
is $other, "y", 'the next with writes to its own variable';

my %a;
%a<s> = <A B>.map({ $_ }).List;
with %a<s> -> $p { %a<s> := 5 }
is %a<s>, 5, 'an element bound inside its own with';
my $n = 0;
%a<t> = (1..2).map({ $_ }).List;
given %a<t> -> $p { %a<t> := $p.elems; $n++ }
is %a<t>, 2, 'the same for given';

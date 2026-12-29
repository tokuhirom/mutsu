use v6;
use Test;

# `$x max= $y` starts an undefined `$x` at `-Inf`, `min=` at `Inf` (#25400).

plan 14;

{ my $x; $x max= NaN; is $x, -Inf, '`max=` NaN on an undefined variable' }
{ my $x; $x min= NaN; is $x, Inf, '`min=` NaN' }
{ my $x; $x max= 5; is-deeply $x, 5, '`max=` a number' }
{ my $x; $x min= 'a'; is $x, 'a', '`min=` a string' }
{ my $x; $x max= (1, 2); is-deeply $x, $(1, 2), '`max=` a list' }
{ my Int $x; $x max= 3; $x max= 2; is $x, 3, 'a typed variable' }
{ my %h; %h<a> max= NaN; is %h<a>, -Inf, 'a hash element' }
{ my @a; @a[1] min= NaN; is @a[1], Inf, 'an array element' }
{ my $x = NaN; $x max= 3; is $x, NaN, 'a defined NaN is compared' }

{
    class Peak {
        has $!top;
        method see($v) { $!top max= $v; $!top }
    }
    my $peak = Peak.new;
    my $last;
    $last = $peak.see($_) for ^300;
    is $last, 299, 'an attribute in a method called many times';
    is Peak.new.see(NaN), -Inf, 'and in a fresh object after that';
}

{
    sub top(@v) { my $best; for @v { $best max= $_ }; $best }
    my $r;
    $r = top((1, 5, 3)) for ^200;
    is $r, 5, 'a loop over a list, called many times';
}

# A routine named by a variable is folded pair by pair, `[max]` compares a list.
my &m = &[max];
is ([[&m]] 5e0, NaN, 3e0), 5, '`[[&m]]` folds pairs';
is ([max] 5e0, NaN, 3e0), NaN, '`[max]` compares a list';

use v6;
use Test;

# An endless or unread list assigned to one element stays lazy.

plan 21;

{ my %h; %h<z> = (1..Inf).map(* + 1); is %h<z>[2], 4, 'a hash element'; ok %h<z>.is-lazy, 'which stays lazy'; }
{ my @a; @a[0] = (1..Inf).map(* + 1); is @a[0][2], 4, 'an array element'; }
{ my %h; %h<z> = (1..Inf).grep(* %% 2); is %h<z>[2], 6, '.grep'; }
{ my %h; %h<z> = (1, 2 ... *); is %h<z>[2], 3, 'a sequence'; }
{ my %h; %h<a><b> = (1..Inf).map(* + 1); is %h<a><b>[2], 4, 'a nested element'; }
{ my %h; %h<z> := (1..Inf).map(* + 1); is %h<z>[2], 4, 'a binding'; }
{ my %h; %h<z> //= (1..Inf).map(* + 1); is %h<z>[2], 4, '//='; }
{ my %h; %h<z> = (1..Inf) Z (1..Inf); is-deeply %h<z>[3], (4, 4), 'Z'; }
{ my %h; %h<z> = 1 xx *; is %h<z>[3], 1, 'xx *'; }
{ my class A { has $.h is rw }; my $a = A.new; $a.h = (1..Inf).map(* + 1); is $a.h[2], 4, 'an accessor'; }
{ my $log = ''; my %h; %h<z> = gather { $log ~= 'g'; take 1 }; $log ~= 's'; is %h<z>.List, '1', 'a gather'; is $log, 'sg', 'runs when it is read'; }
{ my @a; for 1..3 -> $i { @a[$i - 1] = gather { take $i * 10 } }; is @a.map(*.[0]).join(','), '10,20,30', 'a gather keeps its loop variable'; }
{ my @a; my $n = 1; @a[0] = gather { take $n }; $n = 2; is @a[0][0], 2, 'and reads a variable when it runs'; }
{ my %h; my @w = <a b c>; %h<z> = gather for @w { take .uc }; is-deeply %h<z>.List, ('A', 'B', 'C'), 'gather for'; }

{
    my @seen;
    class Holder { has $.one is rw; has @.many is rw; has %.keyed is rw }
    my $h = Holder.new;
    $h.one = gather { @seen.push('one'); take 1; take 2 };
    is-deeply @seen, [], '$obj.attr = gather {...} does not run it';
    is $h.one[1], 2, 'and the attribute hands out its elements';
    is-deeply @seen, ['one'], 'which runs it once';
    $h.many = gather { take 1; take 2 };
    is-deeply $h.many, [1, 2], 'an @ attribute reads it';
    $h.keyed = gather { take (a => 1) };
    is-deeply $h.keyed, { a => 1 }, 'so does a % attribute';
}

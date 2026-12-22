use Test;

# A hash that holds itself stringifies, also when an element makes the string
# depend on a method call or a warning.

plan 3;

my %h = :1a;
%h<self> = %h;
ok (~%h).contains("a\t1"), 'a self-referencing hash';

my %u = :1a;
%u<self> = %u;
%u<u> = Int;
ok (quietly ~%u).contains("a\t1"), '... with an undefined element';

class S { method Str { 'S!' } }
my %o = s => S.new;
%o<self> = %o;
ok (~%o).contains("s\tS!"), '... with an object of its own Str';

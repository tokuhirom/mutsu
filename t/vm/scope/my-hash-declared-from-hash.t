# `my %h = <hash>` takes a short lane in the VM (`vm_decl_hash_lane`): the new
# hash must stay a copy with its own containers, whatever the source is.
use Test;

plan 29;

sub made() { my %r = a => 1, b => [2, 3]; %r }

for ^3 {
    my %c = made();
    is %c<a>, 1, 'a hash a sub returned';
    %c<a> = 9;
    is %c<b>.elems, 2, '... with its array value itemized';
}

my %src = a => 1, b => [2, 3], c => { d => 4 };
sub copied() {
    my %c = %src;
    %c<a> = 7;
    %c<b>.push: 5;
    %c<new> = 1;
    %c
}
copied() for ^3;
is %src<a>, 1, 'the source keeps its value';
is %src<b>.elems, 5, '... and shares the nested array';
nok %src<new>:exists, '... and its keys';

sub cells() {
    my $s = '';
    for ^2 {
        my %from = x => 1;
        $_++ for %from.values;
        my %c = %from;
        %from<x> = 50;
        $s ~= %c<x>;
        %c<x> = 60;
        $s ~= %from<x>;
    }
    $s
}
is cells(), '250250', 'a source whose values are shared containers is still copied';

sub self-ref() {
    my @r;
    for ^3 { my %h = k => $_; my %g = %h; %h = %g; @r.push: %h<k> }
    @r.join(',')
}
is self-ref(), '0,1,2', 'a hash assigned back and forth';

sub from-map() { my %c = Map.new((a => (1, 2))); %c<a> = 3; %c<b> = 4; %c }
is from-map().elems, 2, 'a Map becomes a mutable Hash';
is from-map().^name, 'Hash', '... of type Hash';

my Int %typed = a => 1;
sub from-typed() { my %c = %typed; %c<a> = 'str'; %c }
is from-typed()<a>, 'str', 'a typed source does not pass its type on';

my %obj{Any} = 1 => 'one';
sub from-obj() { my %c = %obj; %c.keys[0] }
isa-ok from-obj(), Str, 'an object hash source gets Str keys';

my %def is default(42);
%def<a> = 1;
sub from-def() { my %c = %def; %c<nope> }
nok from-def().defined, 'a source default is not copied';

sub slurpy(*%o) { my %c = %o; %c<a> = %c<a> + 1; %c }
is slurpy(a => 1)<a>, 2, 'a slurpy hash';
is slurpy(a => 1, l => (1, 2))<l>.elems, 2, '... with a list value';

sub named() { my %copy = %src; %copy.VAR.name }
is named(), '%copy', 'the new hash is named after its variable';

sub closure() { my %c = made(); my &f = { %c<a>++ }; f(); f(); %c<a> }
is closure(), 3, 'a captured hash';

sub nested-loop() {
    my @all;
    for 1..3 -> $i { my %h = made(); %h<i> = $i; @all.push: %h }
    @all.map(*<i>).join(',')
}
is nested-loop(), '1,2,3', 'each iteration declares its own hash';

class C { has %.b = m => 1; method go() { my %l = %!b; %l<m>++; %!b<m> ~ %l<m> } }
is C.new.go, '12', 'an attribute source';
is (C.new.go for ^2).join(','), '12,12', '... repeatedly';
sub empty() { my %e = %(); %e.elems }
is empty(), 0, 'an empty hash';
sub with-nil() { my %n = %(a => Nil); %n<a> }
nok with-nil().defined, 'a Nil value';
my %r = made();
{ my %r2 = %r; %r2<a> = 5 }
is %r<a>, 1, 'a block-level copy';
sub item() { my $x = { a => 1 }; my %c = $x; %c<a> = 2; $x<a> ~ %c.elems }
is item(), '11', 'an itemized hash gives its entries';
is made().raku.EVAL<b>[1], 3, 'round trip';
sub twice() { my %a = made(); my %b = %a; %b<b> = 0; %a<b>.elems }
is twice(), 2, 'a copy of a copy';

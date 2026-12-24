use Test;

# An element or a sigilless name bound to a read-only parameter stands for the
# value the parameter was given, and refuses an assignment.

plan 17;

sub hash-element($v) {
    my %h;
    %h<a> := $v;
    dies-ok { %h<a> = 1 }, 'a hash element bound to a parameter refuses an assignment';
    is %h<a>, 3, 'and keeps its value';
    %h<a>:delete;
    %h<a> = 5;
    is %h<a>, 5, 'a new element under the same key is assignable';
}
hash-element(3);

sub array-element($v) {
    my @a;
    @a[0] := $v;
    dies-ok { @a[0] = 1 }, 'an array element bound to a parameter refuses an assignment';
    dies-ok { @a[0]++ }, 'and an increment';
    is-deeply @a, [3], 'and keeps its value';
}
array-element(3);

my %loop;
for 1, 2 -> $v { %loop{$v} := $v }
dies-ok { %loop<1> = 5 }, 'an element bound to a loop variable refuses an assignment';
is-deeply %loop, %('1' => 1, '2' => 2), 'every element keeps the value of its round';

my @source = 1, 2;
my %rw;
for @source -> $v is rw { %rw{$v} := $v }
%rw<1> = 5;
is-deeply @source, [5, 2], 'an element bound to an `is rw` variable writes through';

sub copied($v is copy) {
    my %h;
    %h<a> := $v;
    %h<a> = 7;
    $v
}
is copied(3), 7, 'an element bound to an `is copy` parameter writes through';

sub container-in-parameter($v) {
    my @a;
    @a[0] := $v;
    @a[0].push: 3;
    $v
}
is-deeply container-in-parameter([1]), [1, 3], 'the value itself is shared';

sub sigilless($n) {
    my \b = $n;
    dies-ok { b = 1 }, 'a sigilless name bound to a parameter refuses an assignment';
    is b, 3, 'and keeps its value';
}
sigilless(3);

sub sigilless-of-alias($n) {
    my $alias := $n;
    my \b = $n;
    dies-ok { b = 1 }, 'also when the parameter was bound to another variable before';
}
sigilless-of-alias(3);

my @inner = 1, 2;
my %hash = a => 1;
my @o;
@o[0] := @inner;
@o[1] := @inner;
@o[2] := %hash;
@o[3] := %hash;
ok @o[0] =:= @o[1], 'two elements bound to one array are the same container';
ok @o[2] =:= @o[3], 'two elements bound to one hash are the same container';
my @other = [1, 2], [1, 2];
nok @other[0] =:= @other[1], 'two elements holding equal arrays are not';

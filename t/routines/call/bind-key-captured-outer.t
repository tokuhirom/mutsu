use Test;

# An element bind `%obj<k> := $var` on an object with a user BIND-KEY /
# BIND-POS hands the method the variable's container, also when the bind
# runs in a closure or sub and `$var` is a captured outer lexical (#21072).

plan 9;

class H does Associative {
    has %!h;
    method BIND-KEY($key, Mu \value) is raw { %!h{$key} := value }
    method AT-KEY($key) is raw { %!h{$key} }
}

class P does Positional {
    has @!a;
    method BIND-POS($i, Mu \value) is raw { @!a[$i] := value }
    method AT-POS($i) is raw { @!a[$i] }
}

{
    my $b = 42;
    my %hash := H.new;
    %hash<a> := $b;
    $b = 10;
    is %hash<a>, 10, 'same-frame bind keeps the container';
}

{
    my $b = 42;
    my %hash := H.new;
    my &t = { %hash<a> := $b; $b = 10; %hash<a> };
    is t(), 10, 'a closure binds the outer container';
}

{
    my $b = 42;
    my %hash := H.new;
    sub s { %hash<a> := $b }
    s();
    $b = 10;
    is %hash<a>, 10, 'a sub binds the outer container; a later outer write shows through';
}

{
    my $b = 42;
    my %hash := H.new;
    sub s2 { %hash<a> := $b }
    s2();
    %hash<a> = 7;
    is $b, 7, 'a write through the object reaches the outer variable';
}

{
    my $b = 1;
    my @p := P.new;
    sub s3 { @p[0] := $b }
    s3();
    $b = 2;
    is @p[0], 2, 'BIND-POS in a sub binds the outer container';
}

{
    my $b = 1;
    my %h := H.new;
    my &o = { my &i = { %h<x> := $b }; i() };
    o();
    $b = 3;
    is %h<x>, 3, 'two closure levels deep';
}

{
    my %h := H.new;
    for 1..3 -> $n {
        my $v = $n;
        my &t = { %h{$n} := $v };
        t();
        $v *= 10;
    }
    is-deeply (%h<1>, %h<2>, %h<3>), (10, 20, 30), 'each loop iteration binds its own container';
}

{
    my %h := H.new;
    my $v = 5;
    my &t = { %h<a> := $v };
    t();
    t();
    $v = 6;
    is %h<a>, 6, 'rebinding twice keeps one container';
}

our $g = 1;
{
    my %h := H.new;
    sub s4 { %h<g> := $g }
    s4();
    $g = 9;
    is %h<g>, 9, 'an our variable';
}

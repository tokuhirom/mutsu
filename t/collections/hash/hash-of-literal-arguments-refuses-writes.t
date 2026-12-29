use v6;
use Test;

# A value of a `*%h` or `*@a` is the argument itself. One that was written as a
# literal is in no container, however the method is called (#25400).

plan 14;

class C {
    method named(*%h) { %h<a> = 99; %h<a> }
    method positional(*@a) { @a[0] = 99; @a[0] }
}

my $obj = C.new;
my @objects = $obj, C.new;
my $named = 'named';
my $positional = 'positional';
my $v = 1;

dies-ok { $obj."$named"(:a(1)) }, 'a name computed at run time, a literal named argument';
dies-ok { $obj."$positional"(1) }, 'the same with a positional argument';
dies-ok { C.new."$named"(:a(1)) }, 'an invocant that is no variable';
dies-ok { @objects>>.named(:a(1)) }, 'a hyper method call';
dies-ok { @objects>>.positional(1) }, 'the same with a positional argument';
dies-ok { @objects>>."$named"(:a(1)) }, 'a hyper call of a computed name';
is $obj."$named"(:a($v)), 99, 'a variable is a container';
is $v, 99, 'which the method writes';

sub nested(*%h) {
    my @q;
    @q[0] = %h;
    dies-ok { @q[0]<a>++ }, 'a step of a value through an array element';
    dies-ok { @q[0]<a> = 5 }, 'a store of one';
    my %q;
    %q<x> = %h;
    dies-ok { %q<x><a> += 5 }, 'a compound store through a hash element';
    is %h<a>, 1, 'the value is unchanged';
    lives-ok { @q[0]<b> = 5 }, 'a new key gets a container';
    is ++@q[0]<b>, 6, 'which can be stepped';
}
nested(:a(1));

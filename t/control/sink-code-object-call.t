use v6;
use Test;

# `$c()` as a statement sinks what the code object answers, also a value it
# hands back in a variable (#24885).

plan 12;

my $sunk = 0;
class Sinkable { method sink { $sunk++ } }
my $object = Sinkable.new;

sub sinks(&code, Int $times, Str $what) {
    $sunk = 0;
    code();
    is $sunk, $times, $what;
}

my $variable  = -> { $object };
my $fresh     = -> { Sinkable.new };
my $parameter = -> $x { $x };
my $routine   = sub { $object };
my $rw        = sub () is rw { $object };
my $return-rw = sub { return-rw $object };
my @codes     = $variable;
my &named     = $variable;

sinks { $variable(); 1 }, 1, 'a block that answers a variable';
sinks { $fresh(); 1 }, 1, 'a block that answers a new object';
sinks { $parameter($object); 1 }, 1, 'a block that answers its parameter';
sinks { $routine(); 1 }, 1, 'an anonymous routine';
sinks { $rw(); 1 }, 0, 'an `is rw` routine answers the container';
sinks { $return-rw(); 1 }, 0, 'so does one with return-rw';
sinks { @codes[0](); 1 }, 1, 'a code object in an array';
sinks { $variable.(); 1 }, 1, 'the method form of the call';
sinks { &named(); 1 }, 1, '&named()';
sinks { named(); 1 }, 0, 'a call by name does not sink the variable';

{
    sub failing { fail "x" }
    my $failure = failing;
    throws-like { $parameter($failure); 1 }, Exception, message => "x",
        'a Failure in a variable throws when it is sunk';
}

{
    my @ran;
    my $seq = (1..3).map({ @ran.push: $_ });
    my $code = -> { $seq };
    $code();
    is-deeply @ran, [1, 2, 3], 'a Seq in a variable runs when it is sunk';
}

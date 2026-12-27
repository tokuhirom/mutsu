use v6;
use Test;

# `$c();` sinks what the code object answers, also a value it hands back in a
# variable (#24885).

plan 33;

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
my $nested    = -> { -> { $object } };
my @codes     = $variable;
my %codes     = c => $variable;
my &named     = $variable;
my class Holder {
    has &.code;
    method run { &!code(); 1 }
}

sinks { $variable(); 1 }, 1, 'a block that answers a variable';
sinks { $fresh(); 1 }, 1, 'a block that answers a new object';
sinks { $parameter($object); 1 }, 1, 'a block that answers its parameter';
sinks { $routine(); 1 }, 1, 'an anonymous routine';
sinks { $rw(); 1 }, 0, 'an `is rw` routine answers the container';
sinks { $return-rw(); 1 }, 0, 'so does one with return-rw';
sinks { @codes[0](); 1 }, 1, 'a code object in an array';
sinks { %codes<c>(); 1 }, 1, 'a code object in a hash';
sinks { $nested()(); 1 }, 1, 'the call of what a call answers';
sinks { $variable.(); 1 }, 1, 'the method form of the call';
sinks { &named(); 1 }, 1, '&named()';
sinks { named(); 1 }, 0, 'a call by name does not sink the variable';
sinks { Holder.new(code => $variable).run }, 1, 'a code object in an attribute';
sinks { my $r = $variable(); 1 }, 0, 'a value that is assigned is not sunk';

sinks { $variable() if $object; 1 }, 1, 'with an `if` modifier';
sinks { if $object { $variable() }; 1 }, 1, 'in an `if` block';
sinks { for ^2 { $variable() }; 1 }, 2, 'in a `for` block';
sinks { $fresh() for ^2; 1 }, 2, 'a new object with a `for` modifier';
sinks { $variable() for ^2; 1 }, 0, 'a variable with a `for` modifier is not sunk';
sinks { ($variable()); 1 }, 0, 'nor is one in parentheses';

sinks { do $variable(); 1 }, 1, 'behind `do`';
sinks { do { $variable() }; 1 }, 1, 'in a `do` block';
sinks { 1 && $variable(); 1 }, 1, 'as the right operand of `&&`';
sinks { 0 || $variable(); 1 }, 1, 'as the right operand of `||`';
sinks { 1 and $variable(); 1 }, 1, 'as the right operand of `and`';
sinks { 1 && $rw(); 1 }, 0, 'an `is rw` routine as the right operand';
sinks { try $fresh(); 1 }, 1, 'a new object behind `try`';
sinks { try $variable(); 1 }, 0, 'a variable behind `try` is not sunk';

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

{
    my @ran;
    my $seq = (1..3).map({ @ran.push: $_ });
    my $code = sub { $seq };
    $code();
    is-deeply @ran, [], 'one that a routine answers does not';
}

{
    my @ran;
    my $seq = gather { take 1; @ran.push: 1 };
    my $code = -> { $seq };
    $code();
    is-deeply @ran, [1], 'a gather in a variable runs when it is sunk';
}

{
    my $fetched = 0;
    my $proxy = -> { Proxy.new(FETCH => { $fetched++; 3 }, STORE => -> $, $ { }) };
    $proxy();
    ok $fetched > 0, 'a Proxy is fetched';
}

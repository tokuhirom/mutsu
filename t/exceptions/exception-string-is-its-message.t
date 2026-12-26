use v6;
use Test;

# An exception is its message wherever a string is taken of it, also when its
# class computes the message.

plan 27;

class E is Exception { method message { 'm' } }
class Placed is Exception { has $.at; method message { "at $.at" } }

my $e = E.new;
is $e ~ 'x', 'mx', 'on the left of ~';
is 'x' ~ $e, 'xm', 'on the right of ~';
is $e x 2, 'mm', 'x';
is ([~] $e, $e), 'mm', 'a reduction';
is Placed.new(at => 3) ~ '.', 'at 3.', 'a message made from an attribute';
{ my $text = 'a'; $text ~= $e; is $text, 'am', '~=' }
{ my %h; %h{$e} = 1; is-deeply %h, %(m => 1), 'a hash key' }
{ my Str() $s = $e; is-deeply $s, 'm', 'a coercing variable' }
sub coerced(Str() $s) { $s }
is-deeply coerced($e), 'm', 'a coercing parameter';
ok $e ~~ 'm', 'smartmatch against a string';
is ($e ~~ /m/), 'm', 'smartmatch against a regex';
is $e cmp 'n', Less, 'cmp';
is $e leg 'a', More, 'leg';

is X::AdHoc.new(payload => 'q') ~ 'x', 'qx', 'a built-in exception made by hand';
ok X::AdHoc.new(payload => 'q') eq 'q', 'and eq';

{ try die E.new; is $! ~ 'x', 'mx', '$! after die' }

# A Failure throws the exception it was given.
sub failing { fail E.new }
{ my $f = failing(); try $f.uc; isa-ok $!, E, 'a method call on a Failure'; is ~$!, 'm', 'its message' }
{ my $f = failing(); try $f.sink; isa-ok $!, E, 'a sunk Failure' }
{ my $f = E.new.Failure; try $f.throw; isa-ok $!, E, '.Failure.throw' }
{
    my $caught = '';
    { failing().uc; CATCH { when E { $caught = 'E' }; default { $caught = .^name } } }
    is $caught, 'E', 'a CATCH that names the class';
}

# So do a Channel and a Promise.
{ my $c = Channel.new; $c.fail(E.new); try $c.receive; isa-ok $!, E, 'Channel.fail' }
{ my $c = Channel.new; $c.fail(E.new); try { for $c.list { } }; isa-ok $!, E, 'the list of a failed Channel' }
{ my $c = Channel.new; $c.fail('plain'); try $c.receive; isa-ok $!, X::AdHoc, 'a string is wrapped' }

class Other { }
{ my $p = Promise.new; $p.break(Other.new); isa-ok $p.cause, X::AdHoc, 'Promise.break with an object that is no exception' }
{ my $p = Promise.new; $p.break(Other.new); isa-ok $p.cause.payload, Other, 'which is the payload' }
{ my $p = Promise.new; $p.break(E.new); isa-ok $p.cause, E, 'Promise.break with an exception' }

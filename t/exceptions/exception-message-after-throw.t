use Test;

# `.message` on a caught exception is an ordinary method call: the message
# cached at the throw site is only for rendering an uncaught exception, and
# never answers a Raku-level `.message` (ADR-21132 D2).
plan 7;

class E is Exception { has $.message is rw }
try E.new(message => "a").throw;
$!.message = "b";
is $!.message, "b", 'a message attribute changed after the throw is seen';

class X::D is Exception { method message { "dyn: " ~ ($*D // 'none') } }
sub f { my $*D = 'set'; X::D.new.throw }

my $in-catch;
try { f(); CATCH { default { $in-catch = .message } } }
is $in-catch, 'dyn: set', 'inside CATCH, the dynamic scope of the throw';

try f();
is $!.message, 'dyn: none', 'after try, the dynamic variable is gone';

{
    my $*D = 'outer';
    try f();
    is $!.message, 'dyn: outer', 'after try, the caller dynamic variable';
}

try die "plain";
is $!.message, 'plain', 'die with a string';

try X::AdHoc.new(payload => "p").throw;
is $!.message, 'p', 'X::AdHoc payload';

try E.new(message => "m").throw;
is $!.Str, 'm', '.Str of a caught exception';

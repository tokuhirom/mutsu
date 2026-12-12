use Test;

# Proc::Async.path is the program, the command's first element (#21510,
# Proc::Async::Timeout). Expected answers are rakudo 2026.11's.

plan 4;

my $p = Proc::Async.new('sleep', '1');
is $p.path, 'sleep', '.path is the program';
isa-ok $p.path, Str, '... a Str';
is Proc::Async.new(<a b>).path, 'a', 'a command given as one list';

class S is Proc::Async { }
is S.new('ls', '-l').path, 'ls', 'a subclass instance';

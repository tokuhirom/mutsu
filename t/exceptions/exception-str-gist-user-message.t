use Test;

# Exception's Str and gist ask the exception's `message` method, so a user
# `method message` (declared on the class or composed from a role) is the
# text on every call route.

class E is Exception { method message { 'custom msg' } }
my $e = E.new;
is $e.Str, 'custom msg', '.Str';
is $e.gist.lines[0], 'custom msg', '.gist';
my $m = 'Str';
is $e."$m"(), 'custom msg', 'dynamic .Str';
is "$e", 'custom msg', 'interpolation';
is ~$e, 'custom msg', 'prefix ~';
try { E.new.throw };
is $!.Str, 'custom msg', '.Str of a caught exception';

class F is Exception { has $.message }
is F.new(message => 'attr').Str, 'attr', 'a message attribute';

class G is Exception { method message { 'g' }; method Str { 'own Str' } }
is G.new.Str, 'own Str', 'a user Str wins';
is G.new.gist.lines[0], 'g', '.gist still asks message';

class H is X::AdHoc { method message { 'h msg' } }
is H.new.Str, 'h msg', 'an X::AdHoc subclass';

role R[Str $e] { method message { "role says $e" } }
class X::Foo is Exception does R['boom'] { }
is X::Foo.new.Str, 'role says boom', 'message from a parameterized role: .Str';
is X::Foo.new.gist.lines[0], 'role says boom', 'message from a parameterized role: .gist';
my $v = X::Foo.new;
is "$v", 'role says boom', 'message from a parameterized role: interpolation';

done-testing;

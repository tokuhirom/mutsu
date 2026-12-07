use Test;

plan 10;

class X::WithPayload is X::AdHoc { }
my $ex = X::WithPayload.new(payload => 'message');
is $ex.payload, 'message', 'an X::AdHoc subclass inherits payload';
ok X::WithPayload.^can('payload'), 'the inherited accessor is introspectable';
is $ex.message, 'message', 'the inherited message uses the payload';
is $ex.gist, 'message', 'the inherited gist uses the payload';
is $ex."payload"(), 'message', 'quoted lookup reaches the inherited payload row';
is $ex."Str"(), 'message', 'quoted lookup reaches the inherited Str row';
is $ex."Stringy"(), 'message', 'quoted lookup reaches the inherited Stringy row';
throws-like { die $ex }, X::WithPayload, message => 'message',
    'throwing the subclass keeps its payload message';

class X::WithoutLineNumber is X::AdHoc {
    multi method gist(X::WithoutLineNumber:D:) { $.payload }
}
is X::WithoutLineNumber.new(payload => 'custom').gist, 'custom',
    'a custom gist can call the inherited payload accessor';

class X::Unrelated is Exception { }
dies-ok { X::Unrelated.new(payload => 'hidden').payload },
    'an unrelated Exception does not acquire a payload method';

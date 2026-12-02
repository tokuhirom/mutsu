use Test;

# An explicit `.AT-KEY` / `.EXISTS-KEY` method call on an instance whose class
# declares neither reaches `Any`'s, as the subscript forms already did (#19942).

plan 12;

class C { }
is C.new.AT-KEY("x").exception.message, 'Type C does not support associative indexing.',
    'AT-KEY on a plain instance fails like Any.AT-KEY';
nok C.new.EXISTS-KEY("x"), 'EXISTS-KEY on a plain instance is False';
is C.new<x>.exception.message, C.new.AT-KEY("x").exception.message,
    'the method form agrees with the subscript form';

class MyA is Array { }
is MyA.new(1).AT-KEY("n").exception.message, 'Type MyA does not support associative indexing.',
    'an is-Array subclass names itself, not its storage';
nok MyA.new(1).EXISTS-KEY("n"), 'EXISTS-KEY on an is-Array subclass is False';
is MyA.new(7, 8).AT-POS(1), 8, 'the positional protocol still reaches the storage';

role R { }
is R.new.AT-KEY("x").exception.message, 'Type R does not support associative indexing.',
    'a punned role instance reaches Any.AT-KEY';

class D is Mu { }
throws-like { D.new.AT-KEY("x") }, X::Method::NotFound, 'a class declared is Mu has no AT-KEY';

class E { method AT-KEY($k) { "own $k" } }
is E.new.AT-KEY("q"), 'own q', "a class's own AT-KEY wins";
is E.new<q>, 'own q', '... and serves the subscript';

class H is Hash { }
my $h = H.new;
$h<a> = 1;
is $h.AT-KEY("a"), 1, 'an is-Hash subclass answers from its storage';
is-deeply ($h.EXISTS-KEY("a"), $h.EXISTS-KEY("b")), (True, False),
    '... and EXISTS-KEY reads its keys';

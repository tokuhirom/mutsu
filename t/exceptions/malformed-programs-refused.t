use Test;

# Programs rakudo refuses, or runs, that mutsu read in another way (#24380).

plan 16;

class A {
    proto method !p($x) { $x ~ '!' }
    method go { self!p('a') }
}
is A.go, 'a!', 'a private method may be declared with `proto`';

throws-like 'class B1 { proto method !p($x) { 1 }; multi method !p(Int $x) { 2 } }',
    Exception, message => /"Private method 'p' already declared"/,
    '... which no `multi` joins';
throws-like 'class B2 { proto method !p($x) { 1 }; method !p { 2 } }',
    Exception, message => /"Private method 'p' already declared"/,
    '... and which nothing redeclares';

for 'nosuch = 3', 'sub f { }; f = 3', 'say = 3' -> $code {
    throws-like $code, X::Syntax::InfixInTermPosition, infix => '=',
        "`$code` calls a routine that finds no argument";
}

for 'pi = 3', 'e = 3', 'True = 3' -> $code {
    throws-like $code, X::Assignment::RO, "`$code` writes to an immutable value";
}

{
    my \e = my $;
    e = 4;
    is e, 4, 'a sigilless `e` is assigned to';
}

throws-like 'repeat { } while 1 -> $x { }', Exception,
    message => /'Unexpected block in infix position'/,
    'the condition of `repeat { } while` takes no pointy block';

for '/<1>/', '/:i<1> ab/', '/[:s<1> ab]/' -> $code {
    throws-like $code, Exception, message => /'Unrecognized regex metacharacter <'/,
        "`$code` has no assertion";
}

throws-like 'my @a is array = 1, 2', Exception, message => /'array *must* be parameterized'/,
    '`is array` needs an element type';
throws-like 'my $x is int = 3', Exception, message => /'Cannot instantiate a native type'/,
    '`is int` makes no container';

use Test;

# Where a use of `$*t` stands in the scope of a later `my $*t` (#23434).

plan 32;

my $why = X::Dynamic::Postdeclaration;

for
    'try $*t',
    'do $*t',
    'gather $*t',
    'quietly $*t',
    'my $p = start $*t',
    'once $*t',
    'END $*t',
    'INIT $*t',
    '"x" ~~ /$*t/',
    '"x" ~~ m/a $*t/',
    'my $s = "x"; $s ~~ s/x/$*t/',
    'my $s = "x $*t"',
    'my @s = @$*t'
-> $use {
    throws-like $use ~ '; my $*t = 3', $why, "$use is a use in this scope";
}

for
    'sub f($x = $*t) { my $*t = 3 }',
    'sub f(:$x = $*t) { my $*t = 3 }',
    'my &c = -> $x = $*t { my $*t = 3 }',
    'my &c = sub ($x = $*t) { my $*t = 3 }',
    'class A { method m($x = $*t) { my $*t = 3 } }'
-> $code {
    throws-like $code, $why, $code;
}

for
    'try { $*t }; my $*t = 3; 1',
    'my &c = { $*t }; my $*t = 3; 1',
    'my &c = { "$*t" }; my $*t = 3; 1',
    'my $s = "{ 1 || $*t }"; my $*t = 3; 1',
    '"x" ~~ /x {1 || $*t}/; my $*t = 3; 1',
    '"x" ~~ /x <?{1 || $*t}>/; my $*t = 3; 1',
    'sub f($x where { 1 || $*t }) { my $*t = 3 }; 1',
    'sub f($x = $*t) { 1 }; my $*t = 3; f',
    'sub f($x = $*t) { { my $*t = 3 }; 1 }; 1',
    'my $sig = :($x = $*t); { my $*t = 3 }; 1',
    'my $*t = 3; try $*t; 1',
    '{ my $*t = 3 }; 1'
-> $code {
    is EVAL($code), 1, "accepted: $code";
}

{
    try EVAL 'try $*t; my $*t = 3';
    my $error = $!;
    ok $error ~~ X::Comp, 'it is a compile-time error';
    like $error.gist, /'===SORRY!==='/, '... reported under the SORRY header';
}

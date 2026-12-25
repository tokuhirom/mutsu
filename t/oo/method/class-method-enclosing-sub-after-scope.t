use Test;

# A method reaches a routine of the block or routine around its class through
# that scope's binding, after the scope has ended (#23954).

plan 27;

sub v { 'outer' }

{
    my class C { method m { v() } }
    is C.m, 'outer', 'a program-scope sub';
}

sub returned { my sub v { 'inner' }; my class C { method m { v() } }; C }
is returned.m, 'inner', "a routine's own sub, after the call";
is v(), 'outer', '... which does not leak';

sub each-call($n) { my sub v { $n }; my class C { method m { v() } }; C }
is each-call(1).m, 1, 'one call';
is each-call(2).m, 2, 'the next call';

{
    my $c;
    { my sub v { 'block' }; $c = class { method m { v() } } }
    is $c.m, 'block', 'a sub of a block';
}
{
    my $c;
    { my sub v { 'block' }; $c = class { method m { &v() } } }
    is $c.m, 'block', '... called as &v()';
}
{
    my $c;
    { my sub v { 'block' }; $c = class { method m { (1, 2).map({ v() }) } } }
    is $c.m, 'block block', '... from a closure of the method';
}
{
    my $c;
    { my sub v { 'block' }; $c = class { method m { EVAL 'v()' } } }
    is $c.m, 'block', '... from an EVAL in it';
}
{
    my $c;
    { my $n = 1; my sub v { $n++ }; $c = class { method m { v() } }; v() }
    is $c.m, 2, 'the sub shares its variables with the block';
    is $c.m, 3, '... and keeps them';
}
{
    my $c;
    { my sub w { 'w' }; my sub v { w() }; $c = class { method m { v() } } }
    is $c.m, 'w', 'a sub that calls another of the block';
}
{
    my $c;
    { my multi v(1) { 'one' }; my multi v(2) { 'two' }; $c = class { method m($n) { v($n) } } }
    is $c.m(1) ~ $c.m(2), 'onetwo', 'a multi of the block';
}
{
    my $c;
    { my sub v { 'block' }; $c = class { method !p { v() }; method m { self!p } } }
    is $c.m, 'block', 'a private method';
}
{
    my $c;
    { my sub v { 'block' }; $c = class { has $.x; submethod BUILD { $!x = v() } } }
    is $c.new.x, 'block', 'a BUILD submethod';
}
{
    my $c;
    { my sub v { 'block' }; $c = class { has $.x = v() } }
    is $c.new.x, 'block', "an attribute's default";
}
{
    my $c;
    { my sub v($x) { "block$x" }; $c = class { method m($y = v(3)) { $y } } }
    is $c.m, 'block3', "a parameter's default";
}
{
    my $c;
    { my sub v { 'block' }; my role R { method m { v() } }; $c = class :: does R { } }
    is $c.m, 'block', "a role's method";
}
{
    my $c;
    { my sub v { 'block' }; my role R { method m { v() } }; $c = class :: does R { my sub v { 'class' }; method n { v() } } }
    is $c.m, 'block', "... composed into a class with its own sub";
    is $c.n, 'class', "... whose methods call that one";
}

# What hides the outer routine.
{
    my $c;
    { my sub v { 'block' }; $c = class { my sub v { 'class' }; method m { v() } } }
    is $c.m, 'class', "the class body's own sub";
}
{
    my $c;
    { my sub v { 'block' }; $c = class { my &v = { 'class' }; method m { v() } } }
    is $c.m, 'class', "the class body's own code variable";
}
{
    my $c;
    { my sub v { 'block' }; $c = class { method m { my sub v { 'method' }; v() } } }
    is $c.m, 'method', "the method's own sub";
}
{
    my $c;
    { my sub v { 'block' }; $c = class { method m(&v) { v() } } }
    is $c.m({ 'argument' }), 'argument', "the method's parameter";
}

# A class body's own subs live as long as the class.
{ class InBlock { my sub own { 'mine' }; our sub ours { 'ours' }; method m { own() ~ ours() } } }
is InBlock.m, 'mineours', 'the subs of a class declared in a block';
is EVAL('class InEval { my sub own { "mine" }; method m { own() } }').m, 'mine', '... in an EVAL';
{ class WithMulti { my proto own($) { * }; my multi own(1) { 'one' }; my multi own($) { 'any' }; method m($n) { own($n) } } }
is WithMulti.m(1) ~ WithMulti.m(2), 'oneany', '... with a proto';

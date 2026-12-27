use v6;
use Test;

# `5 R+= $x` adds to its right operand, in brackets as well, and a chain of
# them goes from left to right.

plan 17;

{ my $x = 3; 5 [R+=] $x;      is $x, 8, '[R+=]' }
{ my $x = 3; 5 [[R+=]] $x;    is $x, 8, '[[R+=]]' }
{ my $x = 3; 5 [R=] $x;       is $x, 5, '[R=]' }
{ my $x = 3; 5 [R-=] $x;      is $x, -2, '[R-=]' }
{ my $x;     5 [R//=] $x;     is $x, 5, '[R//=]' }
{ my $x = 'a'; 'b' [R~=] $x;  is $x, 'ab', '[R~=]' }
{ my %h;     5 [R+=] %h<a>;   is-deeply %h, {a => 5}, '[R+=] of an element' }
{ my @a;     5 [R=] @a;       is-deeply @a, [5], '[R=] of an array' }
{ my $x = 3; is (5 [R+=] $x), 8, 'the value of [R+=]' }
is-deeply (5 [R==] 3, 5 [R<=] 3), (False, True), 'a reversed comparison assigns nothing';

{
    my $x = 3;
    my $y = 4;
    5 R+= $x R+= $y;
    is-deeply ($x, $y), (8, 12), 'a chain of R+=';
}
{
    my $x = 3;
    my $y = 4;
    5 [R+=] $x [R+=] $y;
    is-deeply ($x, $y), (8, 12), 'a chain of [R+=]';
}

{ my $x = 3; (* [R+=] $x)(5); is $x, 8, '* [R+=] $x is a WhateverCode' }
{ my $x;     (* R= $x)(5);    is $x, 5, '* R= $x is one' }
{ my $x;     (*.succ R= $x)(5); is $x, 6, '... with a method call' }

throws-like 'my @a = 1; 5 R,= @a', X::Syntax::CannotMeta, message => / 'too fiddly' /, 'R,=';
throws-like 'my @a = 1; 5 [R,=] @a', X::Syntax::CannotMeta, message => / 'too fiddly' /, '[R,=]';

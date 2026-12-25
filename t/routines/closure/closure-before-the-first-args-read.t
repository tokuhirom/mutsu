use Test;

# A closure ahead of the first `@_` of the control block around it takes its own
# arguments; one after it reads the block's.

plan 14;

if 5 { my &f = { @_ }; is-deeply [f(3), @_], [[3], [5]], 'if' }
for 5 { my &f = { @_ }; is-deeply [f(3), @_], [[3], [5]], 'for' }
given 5 { my &f = { @_ }; is-deeply [f(3), @_], [[3], [5]], 'given' }
while 5 { my &f = { @_ }; is-deeply [f(3), @_], [[3], [5]], 'while'; last }
if 0 { } else { my &f = { @_ }; is-deeply [f(3), @_], [[3], [0]], 'else' }
if 5 { my &f = sub { @_ }; is-deeply [f(3), @_], [[3], [5]], 'an anonymous sub' }
if 5 { sub h { @_ }; is-deeply [h(3), @_], [[3], [5]], 'a named sub' }
if 5 { my &f = { %_ }; is f(:a)<a>, True, 'a named argument'; is %_.elems, 0, 'none for the block' }
if 5 { my $n = @_; my &f = { @_ }; is-deeply f(), [5], 'after the first read' }
if 5 {
    my &f = { my &g = { @_ }; [g(4), @_] };
    is-deeply [f(3), @_], [[[4], [3]], [5]], 'two closures deep';
}
if 5 {
    my &f = { my $n = @_; my &g = { @_ }; g() };
    is-deeply [f(3), @_], [[3], [5]], 'the inner one shares what the outer has read';
}
{
    my @got;
    for 1, 2 { @got.push: [@_.elems, $^a] }
    is-deeply @got, [[0, 1], [0, 2]], 'a block with $^a leaves @_ empty';
}
sub in-pattern { ~("ab" ~~ / @_ /) }
is in-pattern("b"), 'b', 'an @_ in a pattern is an argument of the routine';

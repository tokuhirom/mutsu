use v6;
use Test;

# The implicit `@_` / `%_` of a routine without a signature is declared by its
# first read: the blocks after that point read the routine's variable (#23158).

plan 46;

{ my sub f { (0..@_.end).map({ @_[$_] }).join(',') }; is f(4, 5), '4,5', 'a map block' }
{ my sub f { my $n = @_; my &g = { @_[0] }; g() }; is f(5), 5, 'a block in a variable' }
{ my sub f { my &g = { @_[0] }; my $x = @_[0]; g(7) ~ $x }; is f(1), '71', 'a block before the first read has its own' }
{ my sub f { my $h = %_; my &g = { %_<a> }; g() }; is f(a => 3), 3, '%_ in a block' }
{ my sub f { my $n = @_; { @_.push(3) }(); @_ }; is f(5, 6), '5 6 3', 'a push in a block' }

{ my sub f { if @_ > 1 { @_[1] } }; is f(5, 6), 6, 'if, read in the condition' }
{ my sub f { my $n = @_; if 1 { @_.elems } }; is f(5, 6), 2, 'if, read before it' }
{ my sub f { my $n = @_; if 1 { @_ = 1, 2, 3 }; @_ }; is f(5, 6), '1 2 3', 'an assignment in an if' }
{ my sub f { if 1 { @_.elems } }; is f(), 1, 'an if before any read takes its condition' }
{ my sub f { my $n = @_; unless 0 { @_[1] } }; is f(5, 6), 6, 'unless' }
{ my sub f { my $n = @_; with 3 { @_[1] } }; is f(5, 6), 6, 'with' }
{ my sub f { my $n = @_; given 3 { default { @_[1] } } }; is f(5, 6), 6, 'default' }
{ my sub f { my $n = @_; my $r; loop { $r = @_[1]; last }; $r }; is f(5, 6), 6, 'loop' }
{ my sub f { my $n = @_; my $r; while $n { $r = @_[1]; last }; $r }; is f(5, 6), 6, 'while' }

{ my sub f { my $n = @_; do { @_.elems } }; is f(5, 6), 2, 'do { }' }
{ my sub f { my $n = @_; try { @_.elems } }; is f(5, 6), 2, 'try { }' }
{ my sub f { my $n = @_; gather { take @_[0] } }; is f(5, 6), '5', 'gather { }' }
{ my sub f { my $n = @_; await start { @_[1] } }; is f(5, 6), 6, 'start { }' }
{ my sub f { my $n = @_; "{@_[0]}" }; is f(5, 6), '5', 'a block in a string' }

{ my sub f { try @_.elems }; is f(1, 2), 2, 'try without a block' }
{ my sub f { gather take @_.elems }; is f(1, 2), '2', 'gather without a block' }
{ my sub f { gather for @_ { take $_ } }; is f(1, 2), '1 2', 'gather for' }
{ my sub f { await start @_.elems }; is f(1, 2), 2, 'start without a block' }
{ my sub f { once @_.elems }; is f(1, 2), 2, 'once without a block' }
{ my sub f { try $^a + 1 }; is f(1), 2, '$^a in try without a block' }
{ my sub f { gather take $^a }; is f(1), '1', '$^a in gather without a block' }

{ my sub f { my $n = @_; -> $x { @_[$x] }(1) }; is f(5, 6), 6, 'a pointy block' }
{ my sub f { my $n = @_; -> { @_[1] }() }; is f(5, 6), 6, 'a pointy block without parameters' }
{ my sub f { my $n = @_; my &g = { @_[0] + $^a }; g(7) }; is f(1), 8, 'a block with a placeholder' }
{ my sub f { my $r = ''; for ^@_ -> $i { $r ~= @_[$i] }; $r }; is f(5, 6), '56', 'a for loop' }

{ my &f = sub { my $n = @_; -> $x { @_[$x] }(1) }; is f(5, 6), 6, 'an anonymous sub' }
{ my &f = { try @_.elems }; is f(1, 2), 2, 'a block' }
{ my &f = { my $n = @_; do { @_[1] } }; is f(1, 2), 2, 'do in a block' }
{ my sub f(*@_) { if 1 { @_.elems } }; is f(1, 2), 2, 'a declared @_ in an if' }
{ my sub f(@_) { do { @_.elems } }; is f([1, 2, 3]), 3, 'a declared @_ in a do' }

throws-like 'my sub f { do { @_ } }', X::Placeholder::Block, 'do before any read';
throws-like 'my sub f { try { @_ } }', X::Placeholder::Block, 'try before any read';
throws-like 'my sub f { start { @_ } }', X::Placeholder::Block, 'start before any read';
throws-like 'my sub f { if 1 { @_ }; do { @_ } }', X::Placeholder::Block, 'a read in an if does not count';
throws-like 'my sub f { -> $x { @_ } }', X::Signature::Placeholder, 'a pointy block before any read';
throws-like 'my sub f { do { $^a } }', X::Placeholder::Block, '$^a in a do';

# `%_` follows the same rule, and a method declares it whether it reads it or not.
throws-like 'sub f { do { %_ } }', X::Placeholder::Block, '`%_` in a `do` block';
throws-like 'sub f { for 1 -> $x { %_ } }', X::Signature::Placeholder, '`%_` in a pointy `for`';
lives-ok { EVAL 'my $m = method { do { %_ } }' }, 'a method literal has a `%_`';
lives-ok { EVAL 'class { has $.a = -> $x { %_ } }' }, 'so has an initializer of an attribute';
lives-ok { EVAL 'class { method m { sub g { -> $x { %_ } } } }' }, '... and a routine inside a method may read it';

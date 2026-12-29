use v6;
use Test;

# `Seq.from-loop` takes one to three code objects (#25263).

plan 5;

throws-like { Seq.from-loop({ a => 1 }) }, X::Multi::NoMatch, 'a hash is no body';
throws-like { Seq.from-loop(5) }, X::Multi::NoMatch, 'nor is a number';
throws-like { Seq.from-loop({ 1 }, 5) }, X::Multi::NoMatch, 'the condition is code too';
throws-like { Seq.from-loop() }, X::Multi::NoMatch, 'a body is required';
is-deeply Seq.from-loop({ 1 }).head(2).List, (1, 1), 'a block is one';

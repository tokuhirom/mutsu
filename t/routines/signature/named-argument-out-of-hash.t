use v6;
use Test;

# `f(|%h)` passes the elements of %h by name (#23527).

plan 10;

{
    sub one($x) { $x }
    sub optional($x, $y?) { $y.defined }
    sub none() { 1 }
    sub slurpy(*%h) { %h }
    sub capture(|c) { c }
    my %b = b => 1;
    my %empty = '' => 1;
    throws-like { one(|%b) }, Exception, message => /'Too few positionals'/, 'one(|%b)';
    throws-like { one(2, |%b) }, Exception, message => /"Unexpected named argument 'b'"/, 'one(2, |%b)';
    throws-like { optional(2, |%b) }, Exception, message => /"Unexpected named argument 'b'"/,
        'optional(2, |%b)';
    is one(|(2,)), 2, 'a positional out of a slip still binds';
    is one((b => 1)).key, 'b', 'so does a Pair in parentheses';
    throws-like { none(|%empty) }, Exception, message => /"Unexpected named argument ''"/,
        'a named argument with an empty name';
    throws-like { one(2, |%empty) }, Exception, message => /"Unexpected named argument ''"/,
        'the same beside a positional';
    is-deeply slurpy(|%empty), %empty, 'a slurpy hash takes it';
    is capture(2, |%empty).raku, '\(2, "" => 1)', 'the .raku of a capture that holds it';
    is capture(2, |%b).raku, '\(2, :b(1))', 'and of one with an ordinary name';
}

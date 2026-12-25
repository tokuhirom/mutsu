use v6;
use Test;

plan 18;

# A scalar is one element: without a dwim arrow on its side it meets a hash of
# one key only.
my %two = a => 1, b => 2;
throws-like { %two »+« 3 }, X::HyperOp::NonDWIM, left-elems => 2, right-elems => 1, '%h »+« 3';
throws-like { 3 »+» %two }, X::HyperOp::NonDWIM, left-elems => 1, right-elems => 2, '3 »+» %h';
throws-like { %two «+« 3 }, X::HyperOp::NonDWIM, '%h «+« 3';
throws-like { bag(1, 2) »+« 3 }, X::HyperOp::NonDWIM, 'a Bag';
throws-like { bag() »+« 3 }, X::HyperOp::NonDWIM, 'an empty Bag';
throws-like { (%two,) »+« 3 }, X::HyperOp::NonDWIM, 'a hash in a list';
is-deeply {a => 1} »+« 3, {a => 4}, 'one key and one scalar';
is-deeply bag(1) »+« 3, (1 => 4).Bag, 'a Bag of one element';
is-deeply %two »+» 3, {a => 4, b => 5}, 'the scalar side dwims';
is-deeply 3 «+« %two, {a => 4, b => 5}, '... on the left';
is-deeply {} «+« 3, {}, 'an empty hash that dwims';
is-deeply 3 »+» {}, {}, '... on the right';

# The same rules for a routine as the operator.
my &add = &[+];
throws-like { %two »[&add]« 3 }, X::HyperOp::NonDWIM, '%h »[&add]« 3';
throws-like { (1, 2) »[&add]« 3 }, X::HyperOp::NonDWIM, '(1, 2) »[&add]« 3';
is-deeply {a => 1} »[&add]« 3, {a => 4}, 'one key »[&add]« 3';

# The message.
throws-like { (1, 2) »+« (1, 2, 3) }, X::HyperOp::NonDWIM,
    message => "Lists on either side of non-dwimmy hyperop of infix:<+> are not of the same length while recursing\nleft: 2 elements, right: 3 elements",
    'the message names the operator';
sub infix:<foo>($a, $b) { 1 }
throws-like { (1, 2) »foo« (1, 2, 3) }, X::HyperOp::NonDWIM, message => /'infix:<foo>'/,
    'a user operator';
throws-like { [»+«] (1, 2), (1, 2, 3) }, X::HyperOp::NonDWIM, 'in a reduction';

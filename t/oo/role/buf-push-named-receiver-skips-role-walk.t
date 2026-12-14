use v6;
use Test;

# `$buf.push` on a named receiver asks whether the receiver is a `role R is
# Hash` pun that declares the method itself. A Buf or a plain class instance
# answers that without walking the role parents (#17429); a pun still finds
# its own method.

plan 7;

my $b = buf32.new;
$b.push($_) for 1, 2, 3;
is $b.list.join(','), '1,2,3', 'buf32 push on a named receiver';

my $b8 = buf8.new(1);
$b8.push(255);
is $b8.list.join(','), '1,255', 'buf8 push on a named receiver';

sub mk() {
    my $s = buf32.new;
    -> $x { $s.push($x); $s.elems }
}
my &f := mk();
f($_) for ^4;
is f(9), 5, 'push through a closure-captured buf keeps growing the same buf';

my $blob = blob8.new(1);
throws-like { $blob.push(2) }, Exception, 'a Blob still refuses push';

role Stack is Hash { method push(*@x) { 'role push' } }
my %h is Stack;
is %h.push(1), 'role push', 'a Hash pun role still answers its own push';

role ParamStack[$tag] is Hash { method push(*@x) { "push $tag" } }
my %p is ParamStack['t'];
is %p.push(1), 'push t', 'a parameterized Hash pun role still answers its own push';

class Plain { has @.items; method push($x) { @!items.push($x); self } }
my $o = Plain.new;
$o.push(1).push(2);
is $o.items.join(','), '1,2', 'a plain class push method is called';

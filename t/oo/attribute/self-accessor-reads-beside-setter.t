use Test;

# Methods that read their object's own accessors in a class that also has a
# setter: the compiler asks such a read for its container, since a later
# operand may write the attribute, and a method kernel or a compiled body
# answers the ones that hand out a value (#22733). Expected values are
# rakudo's.

plan 24;

my constant N = 400;

class P {
    has $!w = 2;
    has $.v is rw = 3;
    has $.ro = 4;
    method w() { $!w }
    method ret() { return $!w }
    method rw() is rw { $!w }
    method rr() { return-rw $!w }
    method list() { ($!w, $!v) }
    method set($n) { $!w = $n }
    method inc() { $!w++; $!w }
    method incv() { $!v++; $!v }
    method incro() { $!ro++; $!ro }

    method twice() { self.w + self.w }
    method mixed() { self.w * self.v - self.ro }
    method declared() { my $x = self.w + self.ret; $x }
    method pair-of() { (self.w, self.ro) }
    method joined() { self.w ~ '/' ~ self.v ~ '/' ~ self.ro }
    method cond() { self.w > self.v ?? self.w - self.v !! self.v - self.w }
    method lists() { my $n = self.list + self.list; $n }
    method w-inc() { self.w + self.inc }
    method ret-inc() { my $x = self.ret + self.inc; $x }
    method rw-inc() { self.rw + self.inc }
    method rw-inc-my() { my $x = self.rw + self.inc; $x }
    method rr-inc() { self.rr + self.inc }
    method rr-inc-my() { my $x = self.rr + self.inc; $x }
    method v-incv() { self.v + self.incv }
    method v-incv-my() { my $x = self.v + self.incv; $x }
    method ro-incro() { self.ro + self.incro }
    method list-inc() { (self.w, self.inc).join(',') }
    method last() { self.w }
}
# A subclass whose methods of the same names do hand out the container.
class Q is P {
    has $.held is rw = 2;
    method w() is rw { $!held }
    method inc() { $!held++; $!held }
}

# The answers of N runs, each on a fresh object, without repeats.
sub answers($class, $method) {
    my @seen;
    for ^N { @seen.push: $class.new."$method"().raku }
    @seen.unique.join('|')
}

is answers(P, 'twice'), '4', 'two reads of a method that answers the attribute';
is answers(P, 'mixed'), '2', 'a method, an `is rw` accessor and a read-only one';
is answers(P, 'declared'), '4', 'a sum held in a variable';
is answers(P, 'pair-of'), '(2, 4)', 'a list of two reads';
is answers(P, 'joined'), '"2/3/4"', 'reads joined to a string';
is answers(P, 'cond'), '1', 'reads in a condition and its branches';
is answers(P, 'lists'), '4', 'a method that answers a list';
is answers(P, 'last'), '2', 'the last value of a method';

is answers(P, 'w-inc'), '5', 'a value read before a later write';
is answers(P, 'ret-inc'), '5', 'the same through `return`, held in a variable';
is answers(P, 'rw-inc'), '6', 'an `is rw` method shows a later write';
is answers(P, 'rw-inc-my'), '6', 'the same, held in a variable';
is answers(P, 'rr-inc'), '6', '`return-rw` shows a later write';
is answers(P, 'rr-inc-my'), '6', 'the same, held in a variable';
is answers(P, 'v-incv'), '8', 'an `is rw` accessor shows a later write';
is answers(P, 'v-incv-my'), '8', 'the same, held in a variable';
is answers(P, 'ro-incro'), '9', 'a read-only accessor does not';
is answers(P, 'list-inc'), '"2,3"', 'a list of a value and a later write';

is answers(Q, 'w-inc'), '6', 'a subclass overrides the method with an `is rw` one';
is answers(Q, 'ret-inc'), '5', 'and leaves another method alone';
is answers(Q, 'twice'), '4', 'two reads of the `is rw` method';

{
    my @seen;
    for ^N { @seen.push: ($_ %% 2 ?? P !! Q).new.w-inc }
    is @seen.unique.sort.join('|'), '5|6', 'both classes at one method';
    is @seen.grep(5).elems, N div 2, 'each with its own answer';
}

{
    my $p = P.new;
    my $sum = 0;
    for ^N { $p.set($_); $sum += $p.twice }
    is $sum, (^N).sum * 2, 'reads after each write';
}

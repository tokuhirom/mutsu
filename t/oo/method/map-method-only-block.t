use Test;

# Blocks that only call a method on the element, run by `.map` and `.grep`:
# the loop calls them without a frame of their own once it knows the method.

plan 25;

my @a = 1, 2;
is @a.map(*.WHICH).join('|'), 'Int|1|Int|2', '.map(*.WHICH)';
is @a.map(*.WHICH).join('|'), 'Int|1|Int|2', 'and from a second block';

sub names(@l) { @l.map(*.^name).join(',') }
is names([1, 'a', 2.5]), 'Int,Str,Rat', '.^name of mixed elements';

sub ab(@l) { @l.map(*.abs).join(',') }
is ab([-1, 2]), '1,2', 'Int elements';
is ab([-1.5, -2]), '1.5,2', 'Rat, then Int';
is ab([-1e0, 3, -4.5]), '1,3,4.5', 'Num, Int, Rat';
is ab(['-7', 3]), '7,3', 'a Str element';

sub up(@l) { @l.map({ .uc }).join(',') }
is up(<a b>), 'A,B', 'a block naming the topic';
is up((1, 'x')), '1,X', 'a number in it';

class P {
    has $.n;
    method uc  { "P$!n" }
    method abs { "abs$!n" }
}
is up(('a', P.new(n => 3), 'b')), 'A,P3,B', 'an object between strings';
is ab([-1, P.new(n => 4), -2]), '1,abs4,2', 'and between numbers';

sub el(@l) { @l.map(*.elems).join(',') }
is el(([1, 2], (3, 4, 5), 6)), '2,3,1', 'lists and a scalar';

is @a.grep(*.is-prime).join, '2', '.grep(*.is-prime)';
sub odd(@l) { @l.grep({ .chars > 1 }).join(',') }
is odd(<a bb c dd>), 'bb,dd', '.grep with a block';

{
    my @m = 1, 2, 3;
    @m.map({ $_++ }).eager;
    is @m.join(','), '2,3,4', 'a block that changes its element';
    my @s = <a b>;
    @s.map({ .=uc }).eager;
    is @s.join, 'AB', '.=uc on the elements';
}

{
    my $warned = 0;
    CONTROL { when CX::Warn { $warned++; .resume } }
    my @u = Str, 'b';
    is @u.map({ .chars }).join(','), '0,1', 'an undefined element';
    is $warned, 1, 'warns once';
}

throws-like { ('a', 'b').map(*.no-such-method).eager }, X::Method::NotFound,
    'a method nothing has', method => 'no-such-method';

{
    my @seen;
    my @r = <x y>.map({ @seen.push(.ord); .ord });
    is @seen.join(','), '120,121', 'the answer used twice';
}

{
    use MONKEY-TYPING;
    sub fl(@l) { @l.map(*.flip).join(',') }
    is fl(<ab cd>), 'ba,dc', '.flip before';
    EVAL 'use MONKEY-TYPING; augment class Str { method shout { self.uc ~ "!" } }';
    is <a b>.map({ ."shout"() }).join, 'A!B!', 'an augmented method';
    is fl(<ab cd>), 'ba,dc', '.flip after';
}

{
    my class Loud is Str { method uc { 'loud' } }
    is up((Loud.new(value => 'q'), 'r')), 'loud,R', 'a subclass of Str with its own method';
}

is (1..4).map(*.Str).map(*.chars).sum, 4, 'one map feeding another';

use v6;
use Test;

# A bare enum key means the enum of the scope it is written in, whatever enum
# with a key of that name the caller has (#25406).

plan 34;

enum Mode <slow fast>;
my enum Gear <low high>;
class K { method where-from { 'outer' } }
class Base { }
class Derived is Base { }

sub body { slow }
sub my-body { low }
sub named(Mode :$m = slow) { $m }
sub positional(Mode $m = slow) { $m }
sub in-block { my &b = { slow }; b() }
sub in-map { (slow, fast).map({ $_ === slow }).List }
sub in-when($x) { given $x { when slow { 'slow' }; default { 'other' } } }
sub in-where($x where { $x === slow }) { 'ok' }
sub returned(--> Mode) { slow }
sub evaluated { EVAL 'slow' }
sub my-evaluated { EVAL 'low' }
sub symbolic { ::('slow') }
sub my-symbolic { ::('low') }
sub in-regex { 'a' ~~ /a { make slow }/; $/.made }
sub type-in-regex { 'a' ~~ /a { make K.where-from }/; $/.made }
sub literal(slow) { 'slow' }
multi sub literals(slow) { 'slow' }
multi sub literals(fast) { 'fast' }
sub nested { sub inner { slow }; inner }
sub kept { state $s = slow; $s }
sub copied(Base $b is copy) { $b = Derived.new; $b.^name }
sub type-term { K }
class Holder {
    has $.m = slow;
    method read { slow }
    method default(Mode :$m = slow) { $m }
    method takes(slow) { 'slow' }
}
role Reader { method read { slow } }
class WithRole does Reader { }

{
    my enum Other <quick slow low>;
    my class K { method where-from { 'inner' } }
    my class Base { }

    is-deeply body(), Mode::slow, 'a routine body';
    is-deeply my-body(), Gear::low, '... with a `my enum` around it';
    is-deeply named(), Mode::slow, 'the default of a named parameter';
    is-deeply positional(), Mode::slow, '... of a positional one';
    is-deeply in-block(), Mode::slow, 'a block in the routine';
    is-deeply in-map(), (True, False), 'a map block';
    is in-when(Mode::slow), 'slow', 'when';
    is in-when(slow), 'other', '... which the key of the caller is not';
    is in-where(Mode::slow), 'ok', 'a where clause';
    is-deeply returned(), Mode::slow, 'a routine with a return type';
    is-deeply evaluated(), Mode::slow, 'EVAL';
    is-deeply my-evaluated(), Gear::low, '... with a `my enum`';
    is-deeply symbolic(), Mode::slow, 'a symbolic reference';
    is-deeply my-symbolic(), Gear::low, '... with a `my enum`';
    is-deeply in-regex(), Mode::slow, 'code in a regex';
    is type-in-regex(), 'outer', '... that names a type';
    is literal(Mode::slow), 'slow', 'a literal parameter';
    dies-ok { literal(slow) }, '... refuses the key of the caller';
    is literals(Mode::slow), 'slow', '... of a multi';
    is literals(Mode::fast), 'fast', '... and the other candidate';
    is-deeply nested(), Mode::slow, 'a nested routine';
    is-deeply kept(), Mode::slow, 'a state variable';
    is-deeply Holder.new.m, Mode::slow, 'the default of an attribute';
    is-deeply Holder.read, Mode::slow, 'a method';
    is-deeply Holder.default, Mode::slow, '... and its default';
    is Holder.takes(Mode::slow), 'slow', '... and its literal parameter';
    is-deeply WithRole.read, Mode::slow, 'a method of a role';
    is copied(Derived.new), 'Derived', 'a typed `is copy` parameter';

    my sub own { slow }
    is-deeply own(), Other::slow, 'a routine of the block sees its enum';
    is-deeply EVAL('slow'), Other::slow, '... and so does an EVAL there';
}

sub caller-in-loop {
    my @seen;
    for ^4 { my enum Inner <slow>; @seen.push: body() }
    @seen
}
is-deeply caller-in-loop(), [Mode::slow xx 4], 'called again and again';
sub type-in-loop { my @seen; for ^4 { my class K { }; @seen.push: type-term.where-from }; @seen }
is-deeply type-in-loop(), ['outer' xx 4], '... for a type';
{
    enum <slow other>;
    sub anonymous { slow }
    is anonymous().value, 0, 'an anonymous enum hides one further out';
}
is-deeply body(), Mode::slow, 'after all of them';

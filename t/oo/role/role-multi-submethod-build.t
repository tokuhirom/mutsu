use Test;

plan 9;

# A role's `multi submethod BUILD` is dispatched: the candidate the
# constructor's named arguments bind to runs, not every candidate in turn.
class A { has $.v }

role M {
    has A $.address;
    has @.log;
    multi submethod BUILD(A:D :$!address) { @!log.push: 'object' }
    multi submethod BUILD(Str:D :$address) {
        @!log.push: 'string';
        $!address = A.new(v => $address);
    }
}

class C does M { }

my $s = C.new(address => 'x');
is $s.address.v, 'x', 'Str candidate builds the attribute';
is-deeply $s.log, ['string'], 'only the Str candidate ran';

my $o = C.new(address => A.new(v => 3));
is $o.address.v, 3, 'object candidate binds the attribute';
is-deeply $o.log, ['object'], 'only the object candidate ran';

# The punned role dispatches the same way (Email::Address's Mailbox).
role P {
    has Str $.name;
    has A $.address is rw is required;
    multi method new(Str $name, Str:D $address) { self.bless(:$name, :$address) }
    multi submethod BUILD(Str :$!name, A:D :$!address) { }
    multi submethod BUILD(Str :$!name, Str:D :$address) {
        $!address = A.new(v => $address);
    }
}
my $p = P.new('n', 'p@example.com');
is $p.name, 'n', 'punned role: attributive parameter bound';
is $p.address.v, 'p@example.com', 'punned role: Str candidate ran';

# A multi TWEAK is dispatched too.
role T {
    has $.seen;
    multi submethod TWEAK(Int :$n!) { $!seen = "int $n" }
    multi submethod TWEAK(Str :$n!) { $!seen = "str $n" }
}
class CT does T { }
is CT.new(n => 4).seen, 'int 4', 'Int TWEAK candidate';
is CT.new(n => 'z').seen, 'str z', 'Str TWEAK candidate';

# No candidate binding is X::Multi::NoMatch naming the role's candidates.
throws-like { C.new(address => 1.5) }, X::Multi::NoMatch,
    message => /'none of these signatures matches'/,
    'no matching BUILD candidate';

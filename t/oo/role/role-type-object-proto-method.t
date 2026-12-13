use Test;

# A method called on a role's type object runs on the role's pun, and the
# pun's `proto method` body runs before the candidate, as on any class
# (#21843).

plan 6;

role F {
    proto method m(|) { "proto(" ~ {*} ~ ")" }
    multi method m(Int $x) { "int $x" }
}
is F.m(1), 'proto(int 1)', 'a role type object runs its proto body';
is F.m(1), 'proto(int 1)', 'so does a second call';
my $f = F;
is $f.m(2), 'proto(int 2)', 'through a variable holding the role';

role T { proto method m(|) { "proto(" ~ {*} ~ ")" } }
role E does T { multi method m(Int $x) { "int $x" } }
is E.m(3), 'proto(int 3)', 'a proto from a role the role does';

# Trait::Traced's shape: the proto blesses the event with the candidate's
# raw result, so the bound array is not itemized.
role Traced {
    has Mu $.result is built(:bind);
    proto method capture(::?ROLE:U: *%args) is raw {
        my Mu $result := {*};
        self.bless: :$result
    }
}
role Event does Traced {
    multi method capture(::?CLASS:U: :&callback, Capture:D :$arguments is raw --> Mu) is raw {
        callback |$arguments
    }
}
my @a;
my $e = Event.capture(callback => @a.^find_method('STORE'), arguments => \(@a, (1, 2, 3)));
isa-ok $e, Event, 'the proto body built the event';
is $e.result.raku, '[1, 2, 3]', 'the bound result is the array itself';

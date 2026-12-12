use Test;

# `callsame` from a user `gist` reaches `Exception.gist` when Exception is in
# the MRO (rakudo: the message), not `Mu.gist`, also when Exception is a
# second parent (X::Protocol's `class X::Protocol is X::Protocol::Internal
# is Exception`, with `method gist { return callsame unless $.origin; ... }`).

plan 4;

class Internal { method extra { () } }
class P is Internal is Exception {
    has $.origin;
    method message { "pmsg" }
}
class H is P {
    method gist { return callsame unless $.origin; "with origin" }
}
is H.new.gist, 'pmsg', 'callsame reaches Exception.gist through a second parent';
is H.new(origin => 1).gist, 'with origin', 'the override still answers';

class E is Exception {
    method message { "emsg" }
    method gist { "<" ~ callsame() ~ ">" }
}
is E.new.gist, '<emsg>', 'callsame from a direct Exception subclass';

class Plain {
    has $.v = 1;
    method gist { "[" ~ callsame() ~ "]" }
}
is Plain.new.gist, '[Plain.new(v => 1)]', 'a plain class still reaches Mu.gist';

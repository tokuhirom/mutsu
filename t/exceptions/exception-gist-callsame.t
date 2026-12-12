use Test;

# A user `method gist` / `method Str` of an exception class that defers with
# `callsame` reaches `Exception`'s method (the message, and the backtrace for
# `gist` once thrown), not `Mu`'s object rendering (#21255, X::Protocol).
# Expected answers are rakudo 2026.11's.

plan 8;

class E is Exception { method message { "emsg" }; method gist { "<" ~ callsame() ~ ">" } }
is E.new.gist, '<emsg>', 'callsame from a user gist renders the message';

class F is Exception { method message { "em" }; method gist { callsame } }
is F.new.gist, 'em', 'a bare callsame gist does not recurse';

class G is Exception { method message { "gm" }; method Str { "[" ~ callsame() ~ "]" } }
is G.new.Str, '[gm]', 'callsame from a user Str renders the message';

class H is Exception { method message { "hm" } }
is H.new.gist, 'hm', 'a class with no gist of its own still gists its message';

class I is Exception { method gist { "i:" ~ callsame } }
is I.new.gist, 'i:Unthrown I with no message', 'no message: the unthrown rendering';

class X::P is X::AdHoc { method gist { "p:" ~ callsame } }
is X::P.new(payload => "pay").gist, 'p:pay', 'an X::AdHoc subclass renders its payload';

class X::Origin is Exception {
    has $.origin;
    method message { "boom" }
    method gist { return callsame unless $.origin; "from $.origin" }
}
is X::Origin.new.gist, 'boom', 'the X::Protocol shape: callsame without an origin';

try { E.new.throw; CATCH { default { is .gist.lines[0], '<emsg', 'a thrown exception gists message and backtrace' } } }

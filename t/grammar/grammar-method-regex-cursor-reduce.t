use Test;

# A grammar `method` that matches by hand: it calls a regex on its own cursor
# (`/.../(self)`) and reduces the result itself (`$cur."!reduce"("name")`),
# as Alma's operator rules (`method infix`, `method postfix`) do. The action
# fires once, on the cursor with its captures, and the engine does not fire
# the method's action again on the subrule node.

plan 6;

grammar G {
    token TOP { <word> }
    method word {
        my @ops = <foo bar>;
        if /@ops/(self) -> $cur {
            return $cur."!reduce"("word");
        }
        return /<!>/(self);
    }
}
class A {
    method word($/) { make "W:" ~ ~$/ }
    method TOP($/) { make $<word>.made }
}

is G.parse("bar", :actions(A)).made, 'W:bar', 'a regex on the cursor, reduced by hand';
nok G.parse("baz", :actions(A)), 'the failure cursor fails the subrule';
is /b./("abc".match(/a/)).Str, 'bc', 'a regex called on a Match continues at its end';

grammar P {
    token TOP { <term> <postfix>* }
    token term { \d+ }
    token arg { \d+ }
    method postfix {
        if /$<call>=[ '(' ~ ')' <arg> ]/(self) -> $cur {
            return $cur."!reduce"("postfix");
        }
        return /<!>/(self);
    }
}
my @fired;
class PA {
    method arg($/) { make "A" ~ $/ }
    method postfix($/) {
        @fired.push(~$/);
        make "P[" ~ ($<call> ?? "call " !! "") ~ ($<arg> ?? $<arg>.made !! "noarg") ~ "]";
    }
    method TOP($/) { make $<term> ~ ":" ~ $<postfix>.map(*.made).join(",") }
}

is P.parse("1(2)(3)", :actions(PA)).made, '1:P[call A2],P[call A3]',
    'the action sees the captures of the regex run on the cursor';
is-deeply @fired, ['(2)', '(3)'], 'the action runs once per reduction';

grammar N {
    token TOP { <word> }
    method word { /\w+/(self) }
}
my $word-fired = False;
class NA { method word($/) { $word-fired = True } }
N.parse("abc", :actions(NA));
nok $word-fired, 'a method that does not reduce fires no action of its own name';

use v6;
use Test;

# The code in a grammar rule (`:my` initializers, blocks, assertions, call
# arguments) sees the rule's cursor as `self`, positioned where the rule was
# entered (#23986).

plan 15;

my @seen;

{
    my grammar G { method h { 42 }; token TOP { :my $x = self.h; a { @seen.push: $x } } }
    @seen = (); G.parse("a");
    is-deeply @seen, [42], 'a `:my` initializer calls a method on self';
}
{
    my grammar G { method h { 42 }; token TOP { :my $*x = self.h; a { @seen.push: $*x } } }
    @seen = (); G.parse("a");
    is-deeply @seen, [42], 'so does a dynamic one';
}
{
    my grammar G { has $.n = 7; token TOP { :my $x = $!n; :my $y = self.n; a { @seen.push: $x, $y } } }
    @seen = (); G.parse("a");
    is-deeply @seen, [7, 7], 'an initializer reads an attribute';
}
{
    my grammar G { has $.n = 7; token TOP { :my $*x = $!n; a { @seen.push: $*x } } }
    @seen = (); G.parse("a");
    is-deeply @seen, [7], 'a dynamic one too';
}
{
    my grammar G { has $.n = 7; token TOP { [ :my $x = "$!n;"; a { @seen.push: $x } ] } }
    @seen = (); G.parse("a");
    is-deeply @seen, ['7;'], 'a `;` in a string does not end the declaration';
}
throws-like 'grammar G { has $.n; token TOP { :my $x = 1; a $!n } }', X::Attribute::Regex,
    'an attribute after the declaration is still refused';
{
    my grammar G {
        method h { self.pos }
        token TOP { a <b> }
        token b { b :my $x = self.h; c { @seen.push: $x } }
    }
    @seen = (); G.parse("abc");
    is-deeply @seen, [1], 'in a called rule, self is where the rule was entered';
}
{
    my grammar G {
        method h { self.pos }
        token TOP { a <b> }
        token b { :my $*x = self.h; b { @seen.push: $*x } }
    }
    @seen = (); G.parse("ab");
    is-deeply @seen, [1], '... for a dynamic declaration';
}
{
    my grammar G {
        method h { self.pos }
        token TOP { a <b> }
        proto token b {*}
        token b:sym<b> { :my $*x = self.h; <sym> { @seen.push: $*x } }
    }
    @seen = (); G.parse("ab");
    is-deeply @seen, [1], '... and in a proto candidate';
}
{
    my grammar G { token TOP { a <b> }; token b { b (c { @seen.push: self.pos }) } }
    @seen = (); G.parse("abc");
    is-deeply @seen, [1], 'a block in a capture group';
}
{
    my grammar G { token TOP { a <b> }; token b { b c <?{ @seen.push: self.pos; 1 }> } }
    @seen = (); G.parse("abc");
    is-deeply @seen, [1], 'a code assertion';
}
{
    my grammar G { token TOP { a <b> }; token b { b <c(self.pos)> }; token c($n) { c { @seen.push: $n } } }
    @seen = (); G.parse("abc");
    is-deeply @seen, [1], 'an argument of a call';
}
{
    my grammar G { token TOP { a <b> }; token b { b c $(self.pos) } }
    is ~G.parse("abc1"), 'abc1', 'an interpolated expression';
}
{
    my grammar G { method h { self.pos }; token TOP { a [ :my $*x = self.h; b { @seen.push: $*x } ] } }
    @seen = (); G.parse("ab");
    is-deeply @seen, [0], 'a dynamic declaration inside a group';
}
{
    my class C { has $.v = 5; method m { "a" ~~ / :my $x = $!v; a { @seen.push: $x } / } }
    @seen = (); C.new.m;
    is-deeply @seen, [5], 'outside a grammar, self is the one around the regex';
}

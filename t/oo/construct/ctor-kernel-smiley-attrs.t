use Test;

# The construction kernel serves a class with definedness smileys: a provided
# `:D`/`:U` value is checked per call (a violation declines to the general
# path, which raises the error), an unprovided attribute's seed must satisfy
# its smiley. Each case runs a few times so the kernel for its key set is
# built and then reused.

plan 9;

class P {
    has Str:D $.s is required;
    has Int:D $.n = 5;
    has Int:U $.u;
    has $.free;
}

P.new(s => "a") for ^3;
my $p = P.new(s => "x", free => 1);
is-deeply ($p.s, $p.n, $p.u, $p.free), ("x", 5, Int, 1), 'provided :D, defaulted :D, seeded :U';
is P.new(s => "y", n => 7).n, 7, 'a provided :D value replaces the default';

for ^3 {
    throws-like { P.new(s => Str) }, X::TypeCheck::Assignment,
        message => /'expected Str:D but got Str'/,
        'a type object for a required :D attribute' if $_ == 2;
}
for ^3 {
    throws-like { P.new(s => "z", n => Int) }, X::TypeCheck::Assignment,
        message => /'expected Int:D but got Int'/,
        'a type object for a defaulted :D attribute' if $_ == 2;
}
for ^3 {
    dies-ok { P.new(s => "z", u => 3) }, 'a defined value for a :U attribute dies' if $_ == 2;
}
is P.new(s => "after").s, 'after', 'the kernel still serves the class after refusals';

role R { has Str:D $.v is required }
class RC does R { }
RC.new(v => "r") for ^3;
is RC.new(v => "q").v, 'q', 'a role-declared :D attribute';
for ^3 {
    throws-like { RC.new(v => Str) }, X::TypeCheck::Assignment,
        'a type object for a role-declared :D attribute' if $_ == 2;
}

# The #19384 reproducer's shape (YAMLish's Quoted).
role Tag { }
role Element { has Tag $.tag = Tag; has Str $.anchor; }
role Single does Element { has Str:D $.value is required; has Str:D $.type is required; }
class Quoted does Single { }
my Tag $tag; my Str $anchor;
my @q = (^5).map({ Quoted.new(:value("v$_"), :$tag, :$anchor, :type("'")) });
is @q.map(*.value).join(','), 'v0,v1,v2,v3,v4', 'Quoted.new with lazy named variables';

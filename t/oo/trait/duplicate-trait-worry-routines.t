use Test;

# A trait written twice on a routine or a parameter is a worry that names it.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢sub f is pure is pure { 1 }; say f｣
        => ｢Potential difficulties:
    Duplicate 'is pure' trait
    at -e:1
    ------> sub <HERE>f is pure is pure { 1 }; say f
1
｣,
    ｢sub f() is rw is rw { my $x = 1; $x }; say f｣
        => ｢Potential difficulties:
    Duplicate 'is rw' trait
    at -e:1
    ------> sub <HERE>f() is rw is rw { my $x = 1; $x }; say f
1
｣,
    ｢sub f($x is copy is copy) { $x }; say f(1)｣
        => ｢1
｣,
    ｢multi trait_mod:<is>(Routine $r, :$times!) { }; sub f is times is times { 1 }; say f｣
        => ｢1
｣,
    ｢multi trait_mod:<is>(Routine $r, :$times!) { }; sub f is times(1) is times(2) { 1 }; say f｣
        => ｢1
｣,
    ｢multi trait_mod:<is>(Parameter $r, :$foo!) { }; sub f($x is foo is foo) { 1 }; say f(1)｣
        => ｢1
｣,
    ｢sub f is export is export { 1 }; say f｣
        => ｢Potential difficulties:
    Duplicate 'is export' trait
    at -e:1
    ------> sub <HERE>f is export is export { 1 }; say f
1
｣,
    ｢sub f is default is default { 1 }; say f｣
        => ｢Potential difficulties:
    Duplicate 'is default' trait
    at -e:1
    ------> sub <HERE>f is default is default { 1 }; say f
1
｣,
    ｢class A { method m is hidden-from-backtrace is hidden-from-backtrace { 1 } }; say A.m｣
        => ｢1
｣,
    ｢sub f is hidden-from-backtrace is hidden-from-backtrace { 1 }; say f｣
        => ｢1
｣,
    ｢sub f is raw is raw { 1 }; say f｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> sub <HERE>f is raw is raw { 1 }; say f
1
｣,
    ｢sub f is DEPRECATED is DEPRECATED { 1 }; say 1｣
        => ｢1
｣,
    ｢sub f is nodal is nodal { 1 }; say f｣
        => ｢1
｣,
    ｢my &c = -> $x is copy is copy { $x }; say c(1)｣
        => ｢1
｣,
    ｢my &c = sub ($x is copy is copy) { $x }; say c(1)｣
        => ｢1
｣,
    ｢for 1 -> $x is copy is copy { say $x }｣
        => ｢1
｣,
    ｢sub f($x is required is required) { $x }; say f(1)｣
        => ｢1
｣,
    ｢sub f($x is raw is raw) { $x }; say f(1)｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> sub f(<HERE>$x is raw is raw) { $x }; say f(1)
1
｣,
    ｢sub f(:$x is raw is raw) { 1 }; say f(x => 1)｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> sub f(<HERE>:$x is raw is raw) { 1 }; say f(x => 1)
1
｣,
    ｢sub f(*@x is raw is raw) { 1 }; say f(1)｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> sub f(<HERE>*@x is raw is raw) { 1 }; say f(1)
1
｣,
    ｢sub f(\x is raw is raw) { 1 }; say f(1)｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> sub f(<HERE>\x is raw is raw) { 1 }; say f(1)
1
｣,
    ｢sub f($ is raw is raw) { 1 }; say f(1)｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> sub f(<HERE>$ is raw is raw) { 1 }; say f(1)
1
｣,
    ｢sub f(@x is raw is raw) { 1 }; say f([1])｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> sub f(<HERE>@x is raw is raw) { 1 }; say f([1])
1
｣,
    ｢my &c = -> $x is raw is raw { 1 }; say c(1)｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> my &c = -> <HERE>$x is raw is raw { 1 }; say c(1)
1
｣,
    ｢for 1 -> $x is raw is raw { say $x }｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> for 1 -> <HERE>$x is raw is raw { say $x }
1
｣,
    ｢for 1,2 -> $x, Int $y is raw is raw { say $x }｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> for 1,2 -> $x, <HERE>Int $y is raw is raw { say $x }
1
｣,
    ｢multi f() is raw is raw { 1 }; say f()｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> multi <HERE>f() is raw is raw { 1 }; say f()
1
｣,
    ｢sub f($x is raw, $y is raw is raw) { 1 }; say f(1,1)｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> sub f($x is raw, <HERE>$y is raw is raw) { 1 }; say f(1,1)
1
｣,
    ｢sub f($x! is raw is raw) { 1 }; say f(1)｣
        => ｢Potential difficulties:
    Duplicate 'is raw' trait
    at -e:1
    ------> sub f(<HERE>$x! is raw is raw) { 1 }; say f(1)
1
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}

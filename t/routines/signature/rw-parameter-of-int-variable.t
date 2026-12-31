use Test;

# An `is rw` parameter bound to a native variable holds a reference to it, not
# a native variable of its own: a raw parameter takes the reference over, and a
# multi call sees a native argument. This holds for every way a call binds its
# arguments; a `where` clause and an optional parameter ask for the general one.

plan 12;

sub raw($x is raw)                  { $x = 5 }
sub raw-where($x is raw, *@ where True) { $x = 5 }

{
    my int $s = 1;
    my sub through($y is rw) { raw($y) }
    through($s);
    is $s, 5, 'a raw parameter writes through an is rw one';
}
{
    my int $s = 1;
    my sub through($y is rw, *@ where True) { raw($y) }
    through($s);
    is $s, 5, 'the is rw parameter beside a slurpy with a where clause';
}
{
    my int $s = 1;
    my sub through($y is rw, :$k = 2) { raw-where($y) }
    through($s);
    is $s, 5, 'both calls bound with more than plain positionals';
}
{
    my str $s = "a";
    my sub through($y is rw, :$k = 2) { raw($y) }
    dies-ok { through($s) }, 'a str variable refuses the Int';
}
{
    my int $s = 1;
    my sub inner($z is rw, :$k = 2) { raw($z) }
    my sub outer($y is rw, :$k = 2) { inner($y) }
    outer($s);
    is $s, 5, 'through two is rw parameters';
}
{
    my int8 $s = 1;
    my sub store($y is rw, :$k = 2) { $y = 300 }
    store($s);
    is $s, 44, 'a store through the parameter wraps';
    my sub text($y is rw, :$k = 2) { $y = "a" }
    dies-ok { text($s) }, 'and refuses a Str';
}
{
    my int $s = 1;
    my sub typed(int $y is rw, :$k = 2) { raw($y) }
    dies-ok { typed($s) }, 'a parameter of a native type is a native variable';
    my sub same($y is raw, :$k = 2) { raw($y) }
    dies-ok { same($s) }, 'a raw parameter holds the value';
    is $s, 1, 'and the variable keeps its value';
}
{
    multi which(int $) { 'int' }
    multi which(Int $) { 'Int' }
    my int $s = 1;
    my sub light($y is rw) { which($y) }
    my sub general($y is rw, :$k = 2) { which($y) }
    is light($s), 'int', 'a multi call with an is rw parameter';
    is general($s), 'int', 'and with one beside a named parameter';
}

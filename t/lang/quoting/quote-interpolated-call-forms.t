use Test;

# The forms of a method call that interpolate, as they are written outside a
# string: each ends in its argument list.

plan 15;

my $s = 'abc';

is "$s.&{ .uc }()", 'ABC', '.&{ … }()';
is "$s.&{ $_ ~ 1 }().uc()", 'ABC1', 'a call after .&{ … }()';
is "$s.uc.&{ $_ ~ 'x' }()", 'ABCx', 'a method before .&{ … }()';
is "$s.&(&uc)()", 'ABC', '.&(…)()';
is "$s.&{ $^a ~ $^b }(2)", 'abc2', 'a further argument';
is "$s.Str::uc()", 'ABC', 'a qualified method name';
is "$s.Str::uc", 'abc.Str::uc', 'a qualified name without parentheses is text';
is "$s.uc::", 'abc.uc::', 'colons after a name are text';
my $one = class { method n { 7 } }.new;
is "$one.*n() $one.+n()", '7 7', '.*name() and .+name()';
is "$s.!uc()", 'abc.!uc()', '.!name() is text';

class Box {
    method !add($n) { 40 + $n }
    method called { my $box = self; "[$box!add(2)] $box!add(2).succ()" }
    method text { my $x = 5; "$x!add" }
}
is Box.new.called, '[42] 43', 'a private method with parentheses';
is Box.new.text, '5!add', 'without parentheses it is text';
is "$s!", 'abc!', 'an exclamation mark after a variable';
is "$s!(1)", 'abc!(1)', 'and before a parenthesis';
is "http://$s.example::com/", 'http://abc.example::com/', 'a name after a dot is text';

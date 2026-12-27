use Test;

# `&c` parameters with a default that is a block, a routine or a Whatever.
sub twice($x) { $x * 2 }
sub pos($x, &c = { $_ + 1 }) { c($x) }
sub named($x, :&c = { $_ + 1 }) { c($x) }
sub routine-default($x, :&c = &twice) { c($x) }
sub whatever-default($x, :&c = * + 5) { c($x) }
sub reads-earlier($x, $y, :&c = -> $z { $x + $y + $z }) { c(10) }
sub two(:&a = { "a$_" }, :&b = { "b$_" }) { a(1) ~ b(2) }
sub with-more($x, :$n = 3, :&c = { $_ * $n }) { c($x) }
sub not-read(:&c = { die 'called' }) { 'ok' }

for ^3 {
    is pos(1), 2, "positional ($_)";
    is pos(1, { $_ + 100 }), 101, "positional, passed ($_)";
    is named(1), 2, "named ($_)";
    is named(1, c => { $_ + 100 }), 101, "named, passed ($_)";
    is routine-default(4), 8, "a routine ($_)";
    is whatever-default(4), 9, "a Whatever ($_)";
    is reads-earlier(1, 2), 13, "a block over earlier parameters ($_)";
    is two(), 'a1b2', "two defaults ($_)";
    is two(b => { 'x' }), 'a1x', "one of them passed ($_)";
    is with-more(2), 6, "next to a scalar default ($_)";
    is with-more(2, n => 5), 10, "the block sees the scalar ($_)";
    is not-read(), 'ok', "a default nobody calls ($_)";
}

class Point {
    has $.w = 7;
    method pos($x, &c = { $_ + 1 }) { c($x) }
    method named($x, :&c = { $_ + 1 }) { c($x) }
    method attr($x, :&c = { $_ + $!w }) { c($x) }
    method accessor(:&c = { self.w }) { c(0) }
    method routine($x, &c = &twice) { c($x) }
    method keep(:&c = { $_ }) { &c }
}
my $p = Point.new;
for ^3 {
    is $p.pos(1), 2, "method, positional ($_)";
    is $p.pos(1, { 0 }), 0, "method, positional, passed ($_)";
    is $p.named(1), 2, "method, named ($_)";
    is $p.named(1, c => { 0 }), 0, "method, named, passed ($_)";
    is $p.attr(1), 8, "a block that reads an attribute ($_)";
    is Point.new(w => 9).attr(1), 10, "of the object called ($_)";
    is $p.accessor, 7, "a block that calls self ($_)";
    is $p.routine(3), 6, "method, a routine ($_)";
}
is $p.keep()(5), 5, 'the default outlives the call';

# The parameter is in scope in its own default, and undefined there.
my &same = { 'outer' };
sub own-name(:&same = &same) { &same.defined }
nok own-name(), 'a default that names its own parameter';
sub own-name-pos(&same = &same) { &same.defined }
nok own-name-pos(), 'also positional';

# Each call makes its default afresh.
sub fresh($x, :&c = { $x }) { &c }
my @kept = fresh(1), fresh(2), fresh(3);
is @kept.map({ $_() }).join(','), '1,2,3', 'each default closes over its call';
sub counter(:&c = { state $n = 0; ++$n }) { c(); c() }
is (counter(), counter()).join(','), '2,2', 'and has its own state';

# The caller's topic and variables.
$_ = 'topic';
is named(1), 2, 'a call under a topic';
is $_, 'topic', 'keeps the topic';
my &c = { 'file' };
is two(), 'a1b2', 'a variable of the same name outside';
is c(0), 'file', 'stays as it was';

# Type checks.
throws-like { named(1, c => 5) }, X::TypeCheck::Binding::Parameter, 'not a routine';
sub wrong(:&c = 5) { 1 }
dies-ok { wrong() }, 'a default that is no routine';
sub wrong-pos(&c = 5) { 1 }
dies-ok { wrong-pos() }, 'also positional';
is EVAL('sub inner(:&c = { $_ x 2 }) { c("a") }; inner() ~ inner()'), 'aaaa', 'in EVAL';

# multi
multi sub kind(Int $x, :&c = { "int $_" }) { c($x) }
multi sub kind(Str $x, :&c = { "str $_" }) { c($x) }
is (kind(1), kind('a'), kind(2)).join(','), 'int 1,str a,int 2', 'multi candidates';

done-testing;

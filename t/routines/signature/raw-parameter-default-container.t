use Test;

# The default of an omitted raw parameter binds the container it names (#25411).
plan 41;

{
    my $d = 1;
    sub pos($t is raw = $d) { $t = $t + 1; $t }
    is pos(), 2, 'a positional raw parameter takes the variable of its default';
    is $d, 2, '... and writes to it';
    sub named(:$t is raw = $d) { $t = 3 }
    named();
    is $d, 3, 'so does a named one';
    sub term(\t = $d) { t = 4 }
    term();
    is $d, 4, 'and a sigilless one';
    sub paren($t is raw = ($d)) { $t = 5 }
    paren();
    is $d, 5, 'a parenthesized variable';
    sub choice($t is raw = (1 ?? $d !! 0)) { $t = 6 }
    choice();
    is $d, 6, 'the variable that ?? !! picks';
    sub typed(Int $t is raw = $d) { $t = 7 }
    typed();
    is $d, 7, 'a typed parameter';
    multi m($t is raw = $d) { $t = 8 }
    m();
    is $d, 8, 'a multi candidate';
    my &block = -> $t is raw = $d { $t = 9 };
    block();
    is $d, 9, 'a pointy block';
    sub inner-closure($t is raw = $d) { my &z = { $t++ }; z(); z() }
    inner-closure();
    is $d, 11, 'a closure over the parameter';
    sub handed-out($t is raw = $d) is raw { $t }
    handed-out() = 12;
    is $d, 12, 'a parameter handed out as a container';
    sub passed-on($t is raw = $d) { my sub i($u is raw = $t) { $u = 13 }; i() }
    passed-on();
    is $d, 13, 'the default of an inner routine names the parameter';
    sub given-arg($t is raw = $d) { $t = 1 }
    my $other = 0;
    given-arg($other);
    is-deeply ($other, $d), (1, 13), 'an argument is bound in place of the default';
}

{
    my @a = 1, 2;
    sub elem($t is raw = @a[0]) { $t = 9 }
    elem();
    is-deeply @a, [9, 2], 'an array element';
    my %h = a => 1;
    sub value(:$t is raw = %h<a>) { $t = 9 }
    value();
    is-deeply %h, %(a => 9), 'a hash value';
    sub untouched($t is raw = %h<new>) { $t.defined }
    untouched();
    nok %h<new>:exists, 'a missing value is not made by the bind';
    sub made($t is raw = %h<new>) { $t = 1 }
    made();
    is %h<new>, 1, '... but by the store';
    sub whole($t is raw = @a) { $t.push(3) }
    whole();
    is-deeply @a, [9, 2, 3], 'a whole array';
}

{
    my $outer = 1;
    class A {
        has $.ro = 3;
        has $.rw is rw = 1;
        has $!private = 1;
        method private { $!private }
        method read-only(:$t is raw = self.ro) { $t = 9 }
        method accessor(:$t is raw = self.rw) { $t = 9 }
        method attribute($t is raw = $!private) { $t = 9 }
        method outer($t is raw = $outer) { $t = 9 }
    }
    my $o = A.new;
    throws-like { $o.read-only }, Exception, message => /'immutable'/,
        'the value of a read-only accessor is no container';
    $o.accessor;
    is $o.rw, 9, 'an is rw accessor gives its attribute';
    $o.attribute;
    is $o.private, 9, 'a private attribute';
    $o.outer;
    is $outer, 9, 'a variable around the class';
}

{
    my $d = 1;
    sub literal($t is raw = 5) { $t = 9 }
    throws-like { literal() }, Exception, message => /'immutable'/, 'a literal is read-only';
    sub sum($t is raw = $d + 1) { $t = 9 }
    throws-like { sum() }, Exception, message => /'immutable'/, 'so is a computed value';
    sub term(\t = 5) { t = 9 }
    throws-like { term() }, Exception, message => /'immutable'/, 'also in a sigilless parameter';
    my $s = "5";
    sub coerced(Int() $t is raw = $s) { $t = 9 }
    throws-like { coerced() }, Exception, message => /'immutable'/, 'and a coerced one';
    is $s, "5", '... whose variable stays';
    my Str $str = "a";
    sub wrong(Int $t is raw = $str) { }
    throws-like { wrong() }, X::TypeCheck::Binding::Parameter, 'the value is type-checked';
    my Int $int = 3;
    sub store($t is raw = $int) { $t = "s" }
    throws-like { store() }, X::TypeCheck::Assignment, 'the type of the variable holds for a store';
    sub copy($t is copy = $d) { $t = 5 }
    copy();
    is $d, 1, 'an is copy parameter has a container of its own';
    sub plain($t = $d) { $t = 5 }
    throws-like { plain() }, Exception, message => /'readonly'/, 'a plain parameter is read-only';
}

# Defaults that name an earlier parameter.
{
    my $v = 4;
    sub ro($o, $t is raw = $o) { $t = 9 }
    throws-like { ro($v) }, Exception, message => /'readonly'/, 'a read-only parameter';
    is $v, 4, '... whose argument stays';
    sub ro-named(:$o, :$t is raw = $o) { $t = 9 }
    throws-like { ro-named(o => $v) }, Exception, message => /'readonly'/, 'a named one';
    sub around($o) { my sub i($t is raw = $o) { $t = 9 }; i() }
    throws-like { around($v) }, Exception, message => /'readonly'/, 'one of the routine around it';
    sub raw($o is raw, $t is raw = $o) { $t = 9 }
    raw($v);
    is $v, 9, 'a raw parameter gives the variable of its argument';
    sub copied($o is copy, $t is raw = $o) { $t = 5; $o }
    is-deeply (copied($v), $v), (5, 9), 'an is copy parameter its own container';
}

# The topic.
{
    $_ = 1;
    sub own($t is raw = $_) { $t = 5; $_ }
    is own(), 5, "a routine's default takes its own topic";
    is $_, 1, '... not the one around the call';
    my &block = -> $t is raw = $_ { $t = 6 };
    block();
    is $_, 6, "a block's takes the topic around it";
    my @l = 1, 2;
    for @l { my &b = -> $t is raw = $_ { $t = 7 }; b() }
    is-deeply @l, [7, 7], '... which may be an element';
}

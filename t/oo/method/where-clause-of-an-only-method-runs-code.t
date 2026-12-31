use Test;

# An only method whose `where` clause has to run code checks it in the method's
# own frame, right before the body: what the clause sees, when it runs, and what
# a refusal looks like.

my @order;
sub note-order($x, $v) { @order.push($x); $v }

class C {
    has $.max = 5;
    has @.log;
    method chars($x where { .chars > 2 }) { $x ~ '!' }
    method attr($x where { $_ < $!max }) { $x * 2 }
    method meth($x where { self.ok($_) }) { $x * 3 }
    method ok($x) { $x %% 2 }
    method earlier($a, $b where { $b > $a }) { $b - $a }
    my $b-default = True;
    method later($a where { $_ < 10 && $b-default }, $b = 3) { $a + $b }
    method smart($x where Int|Str) { $x.^name }
    method callable($x where &positive) { $x }
    method typed(Str $x where *.starts-with('a')) { $x.uc }
    method copy($x is copy where { $_ ne '' }) { $x ~= 'z'; $x }
    method closure($x where { .so }) { my &f = { $x ~ $_ }; f('k') }
    method topic($x where { $_ > 0.5 }) { $_ // 'none' }
    method dflt($a, $x where { note-order('where', True) }, $c = note-order('default', 7)) { $c }
    method two($x where { note-order('x', $_ ne 'p') }, $y where { note-order('y', $_ ne 'q') }) { "$x$y" }
    method dies($x where { die "clause: $_" if $_ eq 'boom'; True }) { $x }
    method rx($x where /(\d+)/) { ~$0 }
    method code(&c where { .arity == 1 }) { c(4) }
    method recur($n where { $_ >= 0 && $_ <= 40 }) { $n ?? $n + self.recur($n - 1) !! 0 }
    method nested($x where { C.new.chars('abc') eq 'abc!' && $_ }) { $x }
    method named($x where { .defined }, :$k = 2) { $x x $k }
    method rest($x where { .defined }, *@r) { "$x@r[]" }
    sub positive($v) { $v > 0 }
}
class D is C { method chars($x where { .chars > 4 }) { callsame() ~ '?' } }

my $c = C.new;
sub refuses(&code, $what) {
    my $msg = '';
    { code(); CATCH { default { $msg = .message } } }
    like $msg, /'Constraint type check failed in binding'/, "$what refuses";
}
sub warm(&code) { my $r; $r = code() for ^300; $r }

for ^2 {
    is warm({ $c.chars('abc') }), 'abc!', 'the topic';
    refuses { $c.chars('ab') }, 'the topic';
    is warm({ $c.attr(4) }), 8, 'an attribute';
    refuses { $c.attr(5) }, 'an attribute';
    is warm({ $c.meth(4) }), 12, 'a method of self';
    refuses { $c.meth(3) }, 'a method of self';
    is warm({ $c.earlier(2, 5) }), 3, 'an earlier parameter';
    is warm({ $c.later(4) }), 7, 'a variable of the class';
    refuses { $c.later(12) }, 'a variable of the class';
    refuses { $c.earlier(5, 2) }, 'an earlier parameter';
    is warm({ $c.smart('s') }), 'Str', 'a junction of types';
    is warm({ $c.smart(3) }), 'Int', '... its other type';
    refuses { $c.smart(2.5) }, 'a junction of types';
    is warm({ $c.callable(2) }), 2, 'a routine';
    refuses { $c.callable(-2) }, 'a routine';
    is warm({ $c.typed('abc') }), 'ABC', 'a typed parameter';
    refuses { $c.typed('bc') }, 'a typed parameter';
    dies-ok { $c.typed(3) }, 'the type is checked too';
    is warm({ $c.copy('a') }), 'az', 'is copy';
    refuses { $c.copy('') }, 'is copy';
    is warm({ $c.closure('a') }), 'ak', 'a body with a closure';
    is warm({ $c.topic(1) }), 'none', 'the clause leaves no topic behind';
    is warm({ $c.code({ $^a * 2 }) }), 8, 'a code parameter';
    refuses { $c.code({ $^a + $^b }) }, 'a code parameter';
    is warm({ $c.rx('ab12') }), '12', 'a regex sets $/';
    dies-ok { $c.rx('ab') }, 'a regex refuses';
    is $c.recur(20), 210, 'a recursive call';
    is warm({ $c.nested('n') }), 'n', 'a clause that calls such a method';
    is warm({ $c.named('n', k => 3) }), 'nnn', 'beside a named parameter';
    is warm({ $c.named('n') }), 'nn', '... omitted';
    refuses { $c.named(Str) }, 'beside a named parameter';
    is warm({ $c.rest('n', 1, 2) }), 'n1 2', 'beside a slurpy';

    @order = ();
    is $c.dflt(1, 2), 7, 'a clause before a default';
    is @order.join(','), 'where,default', '... in parameter order';
    @order = ();
    refuses { $c.two('p', 'q') }, 'the first of two';
    is @order.unique.join(','), 'x', '... before the second runs';
    @order = ();
    is $c.two('a', 'b'), 'ab', 'both hold';
    is @order.join(','), 'x,y', '... each asked once';

    my $err = '';
    { $c.dies('boom'); CATCH { default { $err = .message } } }
    is $err, 'clause: boom', 'an exception of the clause passes through';
    is $c.dies('ok'), 'ok', '... and the next call is fine';

    my $d = D.new;
    is warm({ $d.chars('abcde') }), 'abcde!?', 'an override, then callsame';
    refuses { $d.chars('abc') }, 'an override';
}

dies-ok { $c.chars }, 'the argument is still required';
dies-ok { $c.chars('abc', 'd') }, 'one too many';

done-testing;

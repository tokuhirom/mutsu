use Test;

# A `return` in a block leaves the activation of the routine that created the
# block, not another activation of the same routine.

plan 27;

{
    sub q($k, &cb) {
        return cb() if $k == 0;
        my $r = q($k - 1, { return "from$k" });
        "after$k-$r"
    }
    is q(2, { "b" }), 'after2-from1', 'a sub that calls itself';
    is q(5, { "b" }), 'after5-after4-after3-after2-from1', '... five levels deep';
}
{
    sub outer {
        my sub q($k, &cb) { return cb() if $k == 0; my $r = q($k - 1, { return "from$k" }); "after$k-$r" }
        q(2, { "b" })
    }
    is outer(), 'after2-from1', 'a nested sub';
}
{
    my $q = sub ($k, &cb) { return cb() if $k == 0; my $r = $q($k - 1, { return "from$k" }); "after$k-$r" };
    is $q(2, { "b" }), 'after2-from1', 'an anonymous sub';
}
{
    class A { method q($k, &cb) { return cb() if $k == 0; my $r = self.q($k - 1, { return "from$k" }); "after$k-$r" } }
    is A.q(2, { "b" }), 'after2-from1', 'a method';
}
{
    multi m(0, &cb) { cb() }
    multi m($k, &cb) { my $r = m($k - 1, { return "from$k" }); "after$k-$r" }
    is m(2, { "b" }), 'after2-from1', 'multi candidates';
}
{
    sub q($k, &cb) { return cb() if $k == 0; my $r = q($k - 1, { { return "from$k" }() }); "after$k-$r" }
    is q(2, { "b" }), 'after2-from1', 'a block in a block';
}
{
    sub q($k, :&cb) { return cb() if $k == 0; my $r = q($k - 1, cb => { return "from$k" }); "after$k-$r" }
    is q(2), 'after2-from1', 'a named argument';
}
{
    sub q($k, &cb --> Str) { return cb() if $k == 0; my $r = q($k - 1, { return "from$k" }); "after$k-$r" }
    is q(2, { "b" }), 'after2-from1', 'with a return type';
}
{
    sub a($k, &cb) { return cb() if $k == 0; my $r = b($k - 1, { return "a$k" }); "aa$k-$r" }
    sub b($k, &cb) { return cb() if $k == 0; my $r = a($k - 1, { return "b$k" }); "bb$k-$r" }
    is a(4, { "x" }), 'aa4-bb3-aa2-b1', 'two subs that call each other';
}
{
    sub q($k, &cb) {
        return cb() if $k == 0;
        my $r = q($k - 1, { fail "from$k" });
        $r ~~ Failure ?? "F" ~ $r.exception.message !! "after$k-$r"
    }
    is q(2, { "b" }), 'Ffrom1', 'fail leaves the creating activation as well';
}
{
    my @log;
    sub q($k, &cb) {
        return cb() if $k == 0;
        LEAVE @log.push: $k;
        my $r = q($k - 1, { return "from$k" });
        "after$k-$r"
    }
    is q(2, { "b" }), 'after2-from1', 'with a LEAVE phaser';
    is @log, [0, 1, 2], '... which runs once per activation';
}

# a block that a built-in runs
{
    sub f($n) { return "z" if $n == 0; my @r = (1..3).map({ return "m$n" if $_ == 2; f($n - 1) }); "end" }
    is f(3), 'm3', '.map';
}
{
    sub f($n) { return "z" if $n == 0; my @r = (1..3).grep({ return "m$n" if $_ == 2; f($n - 1) }); "end" }
    is f(3), 'm3', '.grep';
}
{
    sub f($n) { return "z" if $n == 0; my $r = (1..3).first({ return "m$n" if $_ == 2; f($n - 1); False }); "end" }
    is f(3), 'm3', '.first';
}
{
    sub f($n) { return "z" if $n == 0; my $r = (3, 1, 2).sort({ return "m$n" if $_ == 2; f($n - 1); $_ }).eager; "end" }
    is f(3), 'm3', '.sort';
}
{
    sub q($k, &cb) { return cb() if $k == 0; my $r = (1, 2).first({ q($k - 1, { return "from$k" }) }); "after$k-$r" }
    is q(2, { "b" }), 'after2-1', 'a block made in the block of .first';
}
{
    sub fact($n) { (1,).map({ return 1 if $n < 2; return $n * fact($n - 1) }).eager; 0 }
    is fact(6), 720, 'a recursion through .map';
}

# code in a regex
{
    sub f($n) { return "z" if $n == 0; "ab" ~~ /a { f($n - 1) } b { return "m$n" }/; "end" }
    is f(3), 'm3', 'a code block of a regex';
}
{
    sub q($k, &cb) { return cb() if $k == 0; my $r = q($k - 1, { "x" ~~ /x { return "from$k" }/ }); "after$k-$r" }
    is q(2, { "b" }), 'after2-from1', '... in a block that another activation calls';
}

# an activation that has ended
{
    my &saved;
    sub q($k) {
        if $k == 1 { &saved = { return "dead" }; return "s" }
        q($k - 1);
        saved();
        "after"
    }
    throws-like { q(2) }, X::ControlFlow::Return, 'the creating activation has ended';
}
{
    my &saved;
    sub q($k) {
        if $k == 1 { &saved = { return "dead" }; return "s" }
        my $r = q($k - 1);
        if $k == 3 { my $z = try saved(); return "z:" ~ ($z // $!.^name) }
        $r
    }
    is q(3), 'z:X::ControlFlow::Return', '... seen by try';
}

# still right
{
    sub walk($n, &visit) { visit($n); walk($n - 1, &visit) if $n > 0 }
    sub find($n) { walk(5, { return "found $_" if $_ == $n }); "none" }
    is find(3), 'found 3', 'a block passed down a recursion';
    is find(9), 'none', '... that does not return';
}
{
    sub q($k, &cb) { return EVAL('cb()') if $k == 0; my $r = q($k - 1, { return "from$k" }); "after$k-$r" }
    is q(2, { "b" }), 'after2-from1', 'called from an EVAL';
}
{
    proto p(|) { my $x = {*}; "p$x" }
    multi p(0, &cb) { cb() }
    multi p($k, &cb) { my $r = p($k - 1, { return "from$k" }); "after$k-$r" }
    is p(2, { "b" }), 'pafter2-pfrom1', 'behind a proto with a body';
}

use Test;

# A routine that takes `$_` as a parameter still gives a handler and a loop
# their own `$_` (#24110).

plan 17;

sub caught(Int $_ is copy) { die 'x'; CATCH { default { return .^name } } }
is caught(1), 'X::AdHoc', 'the topic of a CATCH is the exception';

{
    my @seen;
    sub inner(Int $_) {
        { die 'x'; CATCH { when X::AdHoc { @seen.push(.message) } } };
        @seen.push($_);
    }
    inner(1);
    is-deeply @seen, ['x', 1], 'the parameter is back after the handler';
}
{
    my @seen;
    sub deep { die 'deep' }
    sub resumed(Int $_) {
        deep();
        @seen.push($_);
        CATCH { default { @seen.push(.message); .resume } }
    }
    resumed(1);
    is-deeply @seen, ['deep', 1], 'a handler that runs at the throw and resumes';
}
{
    my @seen;
    sub warned(Int $_) {
        warn 'w';
        @seen.push($_);
        CONTROL { when CX::Warn { @seen.push(.message); .resume } }
    }
    warned(1);
    is-deeply @seen, ['w', 1], 'the topic of a CONTROL is the signal';
}
{
    my @seen;
    sub closure(Int $_) {
        my $c = { @seen.push($_) };
        die 'x';
        CATCH { default { $c($_.message); @seen.push(.message) } }
    }
    closure(1);
    is-deeply @seen, ['x', 'x'], 'a closure of the routine called by the handler';
}
multi named(Int :$_) { die 'z'; CATCH { default { return .message } } }
is named(_ => 1), 'z', 'a named parameter';

sub looped(Int $_) { my @r; for 'a' { my $e := $_; @r.push($e) }; @r.push($_); @r }
is-deeply looped(1), ['a', 1], 'a loop topic does not have the type of the parameter';

is-deeply (-> Int $_ { my @r; for 'a' { my $e := $_; @r.push($e) }; @r })(1), ['a'],
    'a pointy block';

class A { method m(Int $_) { my @r; for 'a' { my $e := $_; @r.push($e) }; @r } }
is-deeply A.m(1), ['a'], 'a method';

sub lazily(Int $_) { my @r; for lazy <a b> { my $e := $_; @r.push($e) }; @r }
is-deeply lazily(1), ['a', 'b'], 'a lazy list';

sub written(Int $_) { my @a = 1, 2; for @a { my $e := $_; $e = 'z' }; (@a.List, $_) }
is-deeply written(1), (('z', 'z'), 1), 'a write through the alias reaches the element';

sub typed(Int $_) { my Str @a = <a b>; for @a { my $e := $_; $e = 3 } }
throws-like { typed(1) }, X::TypeCheck, 'the type of the element holds';

for (
    'a loop that ends'       => sub (Int $_ is copy) { for 'a' { my $e := $_ }; $_ = 'q' },
    'a loop left with last'  => sub (Int $_ is copy) { for 'a', 'b' { my $e := $_; last }; $_ = 'q' },
    'a loop that dies'       => sub (Int $_ is copy) { try { for 'a' { my $e := $_; die 3 } }; $_ = 'q' },
    'a loop over a range'    => sub (Int $_ is copy) { for 1..2 { my $e := $_ }; $_ = 'q' },
) -> (:key($name), :value(&code)) {
    throws-like { code(1) }, X::TypeCheck::Assignment, "the parameter keeps its type after $name";
}

sub kept(Int $_ is copy) { for 'a' { my $e := $_ }; $_ = 5; $_ }
is kept(1), 5, 'the parameter can be written after the loop';

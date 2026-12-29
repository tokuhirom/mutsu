use Test;

# Objects of user classes handed to built-in operators, routines and
# constructors: which of the class's own methods is asked, and which error an
# object without a number raises.

plan 11;

class Plain { }
class Number { method Numeric { 19 } }

subtest '`Mu.Bool` is `self.defined`' => {
    my class Undef { method defined { False } }
    my $x = Undef.new;
    is-deeply ?$x, False, '`?`';
    is-deeply $x.so, False, '`.so`';
    is-deeply $x.Bool, False, '`.Bool`';
    is-deeply Bool($x), False, '`Bool()`';
    is ($x ?? 'true' !! 'false'), 'true', 'a condition does not ask it';
    is-deeply !$x, False, '`!` does not either';
    is-deeply $x.not, False, 'nor does `.not`';
    done-testing;
}

subtest 'a class with its own `list`' => {
    my class L { method list { (4, 5) } }
    my $x = L.new;
    is $x.values.elems, 2, '`.values`';
    is values($x).elems, 2, '`values()`';
    is sum($x), 9, '`sum()`';
    is $x.Set.elems, 2, '`.Set`';
    is-deeply set(4) (|) $x, set(4, 5), '`(|)`';
    ok $x.any == 5, '`.any`';
    nok $x.all == 5, '`.all`';
    done-testing;
}

subtest 'an `only` method beside a `multi` of a built-in role' => {
    lives-ok { EVAL 'my class A does Real { method Bridge { 1e0 } }' }, 'a class without one';
    throws-like 'my class A does Real { method Bridge { 1e0 }; method Str { "a" } }', X::AdHoc,
        message => "Cannot have a multi candidate for 'Str' when an only method is also in the package 'A'",
        'one with it is refused';
    done-testing;
}

subtest 'an object without a number' => {
    my $x = Plain.new;
    throws-like { $x + 1 }, X::Multi::NoMatch, '`+`';
    throws-like { $x == 1 }, X::Multi::NoMatch, '`==`';
    throws-like { $x < 1 }, X::Multi::NoMatch, '`<`';
    throws-like { $x div 1 }, X::Multi::NoMatch, '`div`';
    throws-like { $x %% 2 }, X::Multi::NoMatch, '`%%`';
    throws-like { roots($x, 2) }, X::Multi::NoMatch, '`roots`';
    throws-like { expmod($x, 1, 2) }, X::Multi::NoMatch, '`expmod`';
    throws-like { roll($x) }, X::Multi::NoMatch, '`roll`';
    throws-like { (-« ($x, 1)).sink }, X::Multi::NoMatch, '`-«`';
    throws-like { (+« ($x, 1)).sink }, X::Multi::NoMatch, '`+«`';
    done-testing;
}

subtest 'an object with a number' => {
    my $n = Number.new;
    is $n + 1, 20, '`+`';
    is (-« ($n, 1)).List, (-19, -1), '`-«`';
    is roots(Number.new, 1).elems, 1, '`roots`';
    done-testing;
}

subtest 'coercions that a class does not offer' => {
    throws-like { Rat(Plain.new) }, X::Coerce::Impossible, '`Rat()`';
    throws-like { Complex(Plain.new) }, X::Coerce::Impossible, '`Complex()`';
    done-testing;
}

subtest '`Date.new` of an object' => {
    my class S { method Str { '2020-02-03' } }
    dies-ok { Date.new(Plain.new) }, 'an object that is no date';
    dies-ok { Date.new(2020, Plain.new, 1) }, 'an object as the month';
    done-testing;
}

subtest '`Version.new` reads the text of an object' => {
    my class V { method Str { '1.2.3' } }
    is Version.new(V.new).parts, (1, 2, 3), 'the parts';
    done-testing;
}

subtest 'EVAL of an object' => {
    throws-like { EVAL(Plain.new) }, Exception, 'no text to evaluate';
    done-testing;
}

subtest 'the subject of a match' => {
    my class S is Cool { method Str { 'abc' } }
    my $s = S.new;
    ok $s ~~ /b/, 'matches the text';
    is $/.prematch, 'a', '`.prematch`';
    is $/.postmatch, 'c', '`.postmatch`';
    ok $/.orig === $s, '`.orig` is the object';
    512 ~~ /1/;
    is-deeply $/.orig, 512, '`.orig` of a number';
    done-testing;
}

subtest '`.trans` with an object as a rule' => {
    throws-like { 'abc'.trans(Plain.new) }, X::Str::Trans::InvalidArg, 'refused';
    done-testing;
}

use Test;

# An `Any` or `Mu` parameter with a `:D`/`:U` smiley takes the light call paths
# (#24337): the same values are admitted, and the same errors raised, as by the
# general binder.

role R { }
role P[::T] { }
class C { }
class M is Mu { }
enum E <ea eb>;
subset Pos of Int where * > 0;

sub any-u(Any:U $t) { 'u' }
sub any-d(Any:D $t) { 'd' }
sub mu-u(Mu:U $t) { 'u' }
sub mu-d(Mu:D $t) { 'd' }
sub named-u(Any:U :$t) { 'u' }
sub named-d(Any:D :$t!) { 'd' }
sub opt-u(Any:U $t?) { 'u' }
sub two(Mu:U $t, $n) { 'u' }

sub answer(&code) {
    my $r = try code();
    return $r without $!;
    given $! {
        when X::Parameter::InvalidConcreteness { 'c' }
        when X::TypeCheck::Binding::Parameter { 't' }
        default { .^name }
    }
}

my $undef;
my Int $int-undef;
my %expected =
    # a type object that is an Any: `:U` takes it, `:D` refuses its concreteness
    type   => 'u c u c u c u u',
    # one that is only a Mu
    mutype => 't t u c t t t u',
    # an object that is an Any
    object => 'c d c d c d c c',
    muobject => 't t c d t t t c';
my @values =
    type => (Int => Int, Str => Str, Any => Any, Nil => Nil, C => C, R => R,
        'P[Int]' => P[Int], E => E, Pos => Pos, 'Array[Int]' => Array[Int],
        Failure => Failure, 'Int but R' => (Int but R), undef => $undef,
        int-undef => $int-undef),
    mutype => (Mu => Mu, M => M, Junction => Junction),
    object => (Empty => Empty, c => C.new, ea => ea, one => 1, str => 'a', num => 1e0,
        rat => 1.5, true => True, false => False, list => (1, 2), array => [1],
        hash => %(a => 1), allomorph => <42>, but => (3 but R), block => { 1 },
        sub => &answer, whatever => *, range => 1 .. 3, pair => (a => 1),
        buf => Buf.new(1), seq => (1, 2).Seq, lazy => (1 .. *).map(* + 1),
        version => v1.2, set => set(1), date => Date.new(2026, 1, 1)),
    muobject => (m => M.new, IterationEnd => IterationEnd);

for @values -> $group {
    for $group.value.list -> $p {
        my Mu $v := $p.value;
        # Three rounds: a later call may take another path than the first.
        my @got = (^3).map: {
            (answer({ any-u($v) }), answer({ any-d($v) }),
             answer({ mu-u($v) }), answer({ mu-d($v) }),
             answer({ named-u(t => $v) }), answer({ named-d(t => $v) }),
             answer({ opt-u($v) }), answer({ two($v, 1) })).join(' ')
        };
        is @got.unique.join(' | '), %expected{$group.key}, "$group.key(): $p.key()";
    }
}

is opt-u() ~ named-u(), 'uu', 'an omitted `Any:U` binds the type object';

for ^2 {
    is any-d(any(1, 'a')).raku, any('d', 'd').raku, 'a junction autothreads over `Any:D`';
    is any-u(any(Int, Str)).raku, any('u', 'u').raku, 'and over `Any:U`';
    is mu-d(any(1, 2)), 'd', '`Mu:D` takes the junction itself';
    is answer({ any-u(any(Int, 3)) }), 'c', 'an object in the junction is refused by `Any:U`';
}

{
    my $f = Failure.new('boom');
    is any-d($f), 'd', 'a Failure is an object for `Any:D`';
    is answer({ any-u($f) }), 'c', 'and refused by `Any:U`';
    $f.so;
}

throws-like { any-u(3) }, X::Parameter::InvalidConcreteness,
    message => /"any-u" .* "must be a type object of type 'Any'," \s+ "not an object instance of type 'Int'"/;
throws-like { mu-d(Str) }, X::Parameter::InvalidConcreteness,
    message => /"mu-d" .* "must be an object instance of type" \s+ "'Mu', not a type object of type 'Str'"/;
throws-like { any-u(Mu) }, X::TypeCheck::Binding::Parameter,
    message => /'expected Any but got Mu'/;

done-testing;

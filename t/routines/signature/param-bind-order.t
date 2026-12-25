use Test;

# The order in which a signature binds: parameters left to right, and for each
# one the argument or the default, the type check, then the `where`. A `multi`
# runs the `where`s while it chooses, and the winner does not run them again.
# See docs/adr/23784 D3.

plan 23;

my @log;
sub note-it($what, $answer) { @log.push($what); $answer }
sub order(&code) {
    @log = ();
    my $died = '';
    { code(); CATCH { default { $died = .^name } } }
    # Rakudo binds a failing `only` call a second time to word the error.
    @log = @log.unique if $died;
    (@log.join(' ') ~ ($died ?? " | $died" !! ''))
}

# --- only ---
sub f($a where { note-it('wa', True) }, $b = do { note-it('db', 1) },
      $c where { note-it('wc', True) } = do { note-it('dc', 2) }) { @log.push("body $a $b $c") }
is order({ f(1) }),       'wa db dc wc body 1 1 2', 'only: a default runs at its turn, then its where';
is order({ f(1, 2, 3) }), 'wa wc body 1 2 3',       'only: a passed argument runs no default';
is order({ f(1, 5) }),    'wa dc wc body 1 5 2',    'only: some defaults left';

sub later($a, $b = note-it('b', $a + 1), $c = note-it('c', $a + $b)) { @log.push("$a $b $c") }
is order({ later(1) }),   'b c 1 2 3', 'a later default sees the earlier parameters';

sub stops($a where { note-it('wa', False) }, $b = note-it('db', 1)) { @log.push('body') }
is order({ stops(1) }), 'wa | X::TypeCheck::Binding::Parameter', 'a where that fails stops the binding';

sub typed(Int $a, $b where { note-it('wb', True) }) { @log.push('body') }
my $str = 'x';
is order({ typed($str, 1) }), ' | X::TypeCheck::Binding::Parameter', 'a type that fails comes before a later where';

sub typed-late($a where { note-it('wa', True) }, Int $b) { @log.push('body') }
is order({ typed-late(1, $str) }), 'wa | X::TypeCheck::Binding::Parameter', 'an earlier where has run when a later type fails';

sub own(Int $a where { note-it('w', True) }) { @log.push('body') }
is order({ own($str) }), ' | X::TypeCheck::Binding::Parameter', 'the type is checked before the where';

sub dies($a where { note-it('wa', True) }, $b = die('no default')) { @log.push('body') }
is order({ dies(1) }), 'wa | X::AdHoc', 'a default that dies';

# --- named ---
sub n(:$x where { note-it('wx', True) } = note-it('dx', 1), :$y = note-it('dy', 2)) { @log.push("body $x $y") }
is order({ n() }),             'dx wx dy body 1 2', 'named: defaults and wheres in signature order';
is order({ n(y => 5, x => 6) }), 'wx body 6 5',     'named: passed in another order';

# --- multi ---
multi m(Int $a where { note-it('w1', False) }) { @log.push('first') }
multi m(Int $a where { note-it('w2', True) }, $b = do { note-it('d', 1) }) { @log.push("second $b") }
is order({ m(5) }), 'w1 w2 d second 1', 'multi: each where once, the default once, after the choice';
is order({ m(5) }), 'w1 w2 d second 1', 'multi: the same on the second call';
is order({ m(5, 6) }), 'w2 second 6',   'multi: a passed argument';

multi pick-none(Int $a where { note-it('w', False) }) { }
multi pick-none(Str $a) { }
is order({ pick-none(5) }), 'w | X::Multi::NoMatch', 'multi: no candidate';

multi md(Int $a where { note-it('w', True) }, $b = die('no')) { @log.push('body') }
is order({ md(5) }), 'w | X::AdHoc', 'multi: a default that dies in the winner';

# --- method ---
class C {
    method f($a where { note-it('wa', True) }, $b = note-it('db', $a), :$n = note-it('dn', 3)) { @log.push("body $a $b $n") }
    method t(Int $a, $b where { note-it('wb', True) }) { @log.push('body') }
    method w($a where { note-it('wa', False) }) { @log.push('body') }
}
is order({ C.f(1) }),       'wa db dn body 1 1 3', 'method';
is order({ C.t($str, 1) }), ' | X::TypeCheck::Binding::Parameter', 'method: a wrong type';
is order({ C.w(1) }),       'wa | X::TypeCheck::Binding::Parameter', 'method: a where that fails';

# --- closure ---
my &cl = -> $a where { note-it('wa', True) }, $b = note-it('db', $a) { @log.push("body $a $b") };
is order({ cl(4) }),    'wa db body 4 4', 'pointy block';
is order({ cl(4, 5) }), 'wa body 4 5',    'pointy block: a passed argument';
my &ct = -> Int $a, $b = note-it('db', 1) { @log.push('body') };
is order({ ct($str) }), ' | X::TypeCheck::Binding::Parameter', 'pointy block: a wrong type';

# --- repeated, so that a call cache serves it ---
my @seen;
for ^5 { @seen.push(order({ f(1) })) }
is @seen.unique.elems, 1, 'the order does not change once the call is warm';

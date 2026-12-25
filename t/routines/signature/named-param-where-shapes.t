use Test;

# A `where` on a parameter of a routine with named parameters: what it sees,
# when it runs, and what a refused value answers. Each call runs several times,
# so a remembered call answers like the first one.

plan 44;

my @log;
sub note-it($what, $ok = True) { @log.push($what); $ok }
sub logged(&code) { @log = (); my $r = try code(); ($r // $!.^name, @log.join(' ')).join(' | ') }

sub pos(:$x where * > 0) { $x }
sub typed(Int :$x where * > 0) { $x * 2 }
sub needed(Int :$x! where * > 0) { $x * 2 }
sub defaulted(:$x where * > 0 = 5) { $x }
sub computed($n, :$x where * > 0 = $n - 1) { $x }
sub mixed($n where * > 0, :$x = 1) { $n + $x }
sub both($n where * > 0, :$x where { $x > $n } = $n + 1) { "$n $x" }
sub copied(:$x is copy where * > 0) { $x++; $x }
sub blocky(:$x where { note-it("w$x"); $x > 0 }) { note-it('body'); $x }

for ^2 {
    is pos(x => 3), 3, "untyped, pass $_";
    is typed(x => 3), 6, "typed, pass $_";
    is needed(:3x), 6, "required, pass $_";
    is defaulted(), 5, "a constant default, pass $_";
    is defaulted(x => 7), 7, "over a default, pass $_";
    is computed(4), 3, "a computed default, pass $_";
    is mixed(2), 3, "on a positional beside a named, pass $_";
    is mixed(2, x => 5), 7, "both given, pass $_";
    is both(2), '2 3', "reads an earlier parameter, pass $_";
    is both(2, x => 9), '2 9', "and when given, pass $_";
    is copied(x => 1), 2, "is copy, pass $_";
    is logged({ blocky(x => 2) }), '2 | w2 body', "a block runs once, pass $_";
}

for ^2 {
    throws-like { pos(x => -1) }, X::TypeCheck::Binding::Parameter, "refused, pass $_";
    throws-like { computed(1) }, X::TypeCheck::Binding::Parameter, "a refused default, pass $_";
    throws-like { mixed(-2, x => 1) }, X::TypeCheck::Binding::Parameter,
        "a refused positional, pass $_";
    dies-ok { both(3, x => 2) }, "refused against another parameter, pass $_";
    dies-ok { needed(|{}) }, "a missing required one, pass $_";
}

# Left to right: argument or default, then type, then `where`.
sub order(:$a where { note-it('wa') } = note-it('da', 1), :$b where { note-it('wb') } = note-it('db', 2)) {
    note-it('body'); "$a$b"
}
is logged({ order() }), '12 | da wa db wb body', 'defaults and clauses in turn';
is logged({ order(b => 5) }), '15 | da wa wb body', 'with the second given';
is logged({ order(a => 5) }), '52 | wa db wb body', 'with the first given';

sub refuses(:$a where { note-it('wa', False) }, Int :$b) { note-it('body') }
# Rakudo runs a refusing clause again for the message.
is logged({ refuses(a => 1, b => 2) }).subst('wa wa', 'wa'), 'X::TypeCheck::Binding::Parameter | wa',
    'nothing after a refusal runs';
sub dies-in(:$a where { die 'own words' }) { $a }
is (try dies-in(a => 1)) // $!.message, 'own words', 'an exception of the clause is its own';

# A multi's dispatch has run the clause already.
multi sub pick($, :$x! where { note-it('w'); $x > 0 }) { "pos$x" }
multi sub pick($, :$x!) { "any$x" }
is (logged({ pick(0, x => 1) }) , logged({ pick(0, x => 1) })).join(';'), 'pos1 | w;pos1 | w',
    'once for a multi';
is logged({ pick(0, x => -1) }), 'any-1 | w', 'and once when it refuses';

my $outer = 0;
sub writes(:$x where { $outer++; True }) { $outer }
is (writes(x => 1), writes(x => 1), $outer).join(' '), '1 2 2', 'a clause writes an outer variable';

sub caller-x(:$v where * > 0) { my $_v = $v; CALLER::MY::<$mine> // 'none' }
sub calls-it() { my $mine is dynamic = 'here'; caller-x(v => 1) }
is calls-it(), 'here', 'the caller is the caller';
{
    my $x = 'outer';
    pos(x => 1);
    is $x, 'outer', "the caller's variable of the same name";
}

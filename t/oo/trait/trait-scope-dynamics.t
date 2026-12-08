use Test;

# A declaration trait's handler sees the declarator as `$*SCOPE` and the
# routine's multiness as `$*MULTINESS` (#20471).

plan 14;

my @seen;
multi sub trait_mod:<is>(Variable:D $v, :$scoped!) { @seen.push: $*SCOPE ~ " " ~ $v.name }
multi sub trait_mod:<is>(Routine:D $r, :$scoped!) {
    # `~`, not interpolation: Rakudo binds native strs here.
    @seen.push: "[" ~ $*SCOPE ~ "|" ~ $*MULTINESS ~ "] " ~ $r.name;
}

sub seen(Str:D $what) { so @seen.grep(* eq $what) }

my $x is scoped;
ok seen('my $x'), 'a my variable';
our $y is scoped;
ok seen('our $y'), 'an our variable';
sub with-state { state $z is scoped; 1 }
with-state;
ok seen('state $z'), 'a state variable';

sub plain is scoped { }
ok seen('[|] plain'), 'a bare sub: empty scope and multiness';
my sub written-my is scoped { }
ok seen('[my|] written-my'), 'a written my sub';
our sub ours is scoped { }
ok seen('[our|] ours'), 'an our sub';
multi sub m1 is scoped { }
ok seen('[|multi] m1'), 'a multi sub';
my multi sub m2() is scoped { }
ok seen('[my|multi] m2'), 'a my multi sub';
proto sub p1(|) is scoped {*}
ok seen('[|proto] p1'), 'a proto sub';
anon sub an is scoped { }
ok seen('[anon|] an'), 'an anon sub';

class C {
    method meth is scoped { }
    multi method mm is scoped { }
    our method om is scoped { }
}
ok seen('[|] meth'), 'a method';
ok seen('[|multi] mm'), 'a multi method';
ok seen('[our|] om'), 'an our method';

# The binding ends with the declaration.
throws-like { $*SCOPE }, X::Dynamic::NotFound, '$*SCOPE is gone afterwards';

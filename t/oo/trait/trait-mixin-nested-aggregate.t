use v6;
use Test;

# A role a variable trait mixes into an `@`/`%` declaration (through
# `$v.var.VAR.^mixin`) reaches the declaration in a nested scope too: a bare
# block, a block called later, a sub (#21607). Each entry's container is a
# clone of the static one, role included, and the initializer goes through
# the role's STORE.

plan 8;

my @log;
my role Logged {
    method STORE(|args) is raw {
        @log.push: self.^name;
        self.^mixin_base.^find_method('STORE')(self, |args)
    }
}
my role Hi { method hi { 'hi' } }

multi trait_mod:<is>(Variable:D $v, :$logged!) { $v.var.VAR.^mixin: Logged }
multi trait_mod:<is>(Variable:D $v, :$hi!) { $v.var.VAR.^mixin: Hi }

{ my @b is hi; is @b.^name, 'Array+{Hi}', 'a bare block'; }
sub run(&go) { go }
run { my @c is hi; is @c.^name, 'Array+{Hi}', 'a block called later'; };
sub f { my %d is hi; is %d.^name, 'Hash+{Hi}', 'a sub, %' }
f;
sub g { my @e is hi; @e }
isnt g().WHICH, g().WHICH, 'each call gets a container of its own';

{ my @s is logged = 1, 2; is-deeply @log, ['Array+{Logged}'], 'a block initializer runs the role STORE'; is @s.join(','), '1,2', '...and stores'; }
@log = ();
run { my %h is logged = a => 1; is-deeply @log, ['Hash+{Logged}'], 'a called block, %'; is %h<a>, 1, '...and stores'; };

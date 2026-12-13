use v6;
use Test;

# `.VAR` of an Array or Hash variable is the aggregate itself in rakudo, so
# `.VAR.^mixin(R)` composes the role onto the variable's aggregate. A
# variable trait that does this (Trait::Traced's traced `@`/`%`, #20492)
# then sees its role's `STORE` on the declaration's assignment.

plan 7;

my @log;
my role Logged {
    method STORE(|args) is raw {
        @log.push: self.^name;
        self.^mixin_base.^find_method('STORE')(self, |args)
    }
}
my role Hi { method hi { 'hi' } }

my @a;
@a.VAR.^mixin(Hi);
is @a.^name, 'Array+{Hi}', '@a.VAR.^mixin composes onto the Array';
is @a.hi, 'hi', '...whose methods the variable then answers';

my %h;
%h.VAR.^mixin(Hi);
is %h.^name, 'Hash+{Hi}', '%h.VAR.^mixin composes onto the Hash';

my @s;
@s.VAR.^mixin(Logged);
@s = 1, 2;
is-deeply @log, ['Array+{Logged}'], 'a mixed-in STORE runs on assignment';
is @s.join(','), '1,2', '...and the base STORE stores';

multi trait_mod:<is>(Variable:D $v, :$logged!) { $v.var.VAR.^mixin: Logged }
@log = ();
my @t is logged = 3, 4;
is-deeply @log, ['Array+{Logged}'], 'a variable trait mixing in through .VAR sees the initializer';
is @t.join(','), '3,4', '...which is stored';

use Test;

plan 12;

# `does` on an Array/Hash variable composes onto the shared node and leaves
# the variable bound to the plain node (ADR-20967 §3.2, #21224). Every path
# keyed on the variable still reaches the role, and so does every other holder.

role Lc {
    method AT-KEY(::?ROLE:D: \k)          { nextwith(k.lc) }
    method EXISTS-KEY(::?ROLE:D: \k)      { nextwith(k.lc) }
    method DELETE-KEY(::?ROLE:D: \k)      { nextwith(k.lc) }
    method ASSIGN-KEY(::?ROLE:D: \k, \v)  { nextwith(k.lc, v) }
}

my %h = a => 1;
my $s = %h;
%h does Lc;
%h<B> = 2;
is %h<b>, 2, 'an element store goes through the role ASSIGN-KEY';
ok %h<A>:exists, 'and :exists through EXISTS-KEY';
is $s<A>, 1, 'another holder reads through the role AT-KEY';
is (%h<B>:delete), 2, ':delete goes through DELETE-KEY';
is %h.keys.sort.join(','), 'a', 'and removed the mapped key';

my role L { }
my %q;
my %r;
%q does L;
ok %q ~~ L, 'the variable does the role';
nok %r ~~ L, 'an unrelated hash checked afterwards does not';
my $t = %q;
ok $t ~~ L, 'another holder does the role';

my @log;
role Loud { method push(|) { @log.push: 'push'; self } }
my @a = 1, 2;
@a does Loud;
@a.push(3);
is-deeply @log, ['push'], 'a role push wins on the variable';
is @a.elems, 2, 'and the native push did not run';

role R { has $.tag = 'tagged' }
sub mk { my $v = {:x}; (-> { $v does R; 1 }, -> { $v }) }
my ($set, $get) = mk();
$set();
is $get().tag, 'tagged', 'a closure that hands back the captured hash calls the role method';
is $get().^name, 'Hash+{R}', 'and its meta-method sees the composition';

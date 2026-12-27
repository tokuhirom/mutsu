use v6;
use Test;

# The check of an `is required` attribute comes after the BUILD of its class
# and before the initializers and the TWEAK of that class.

plan 15;

my @log;

class Tweaked {
    has $.r is required;
    has $.s = do { @log.push('default'); 1 };
    submethod TWEAK { @log.push('tweak'); $!r = 1 }
    method blessed(|c) { self.bless(|c) }
}
throws-like { Tweaked.new }, X::Attribute::Required, '.new';
throws-like { Tweaked.blessed }, X::Attribute::Required, '.bless';
is-deeply @log, [], '... before an initializer or TWEAK runs';
is Tweaked.blessed(:r(2)).r, 1, 'TWEAK runs when the value was given';

class Built {
    has $.r is required;
    has $.s = do { @log.push('default'); 1 };
    submethod BUILD(:$r) { @log.push('build'); $!r = $r if $r }
    submethod TWEAK { @log.push('tweak') }
    method blessed(|c) { self.bless(|c) }
}
@log = ();
throws-like { Built.new }, X::Attribute::Required, '.new with a BUILD';
throws-like { Built.blessed }, X::Attribute::Required, '.bless with a BUILD';
is-deeply @log, ['build', 'build'], '... after BUILD, before the initializers';
is Built.blessed(:r(2)).r, 2, 'BUILD supplies the value';

class Initialized { has $.r is required = 3; method blessed { self.bless } }
throws-like { Initialized.blessed }, X::Attribute::Required, 'an initializer does not supply the value';

class Parent { submethod TWEAK { @log.push('parent') } }
class Child is Parent { has Str $.r is required; method blessed(|c) { self.bless(|c) } }
@log = ();
throws-like { Child.new }, X::Attribute::Required, 'a class after a parent with a TWEAK';
throws-like { Child.blessed }, X::Attribute::Required, '... through bless';
is-deeply @log, ['parent', 'parent'], '... whose TWEAK has run';

role R { has $.r is required }
class Composed is Parent does R { }
@log = ();
throws-like { Composed.new }, X::Attribute::Required, 'an attribute of a role';
is-deeply @log, ['parent'], '... belongs to the class that composes it';

class RequiredParent { has $.r is required; submethod TWEAK { @log.push('parent') } }
class Later is RequiredParent { has $.s = do { @log.push('default'); 1 } }
@log = ();
try Later.new;
is-deeply @log, [], 'the attribute of the parent is checked before its TWEAK';

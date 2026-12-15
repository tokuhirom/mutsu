unit class PrivateConstAlias;
has @!names is built;
class Selector { ... }
trusts Selector;
method !names { @!names }
method sel { Selector.new(self) }
class Selector {
    has $!parent;
    # A class-body constant naming the trusting class: the private call
    # `$!parent!SUS::names` goes through it (Intl::CLDR's SimpleUnitSet).
    constant SUS = PrivateConstAlias;
    method new($parent) { self.bless: :$parent }
    submethod BUILD(:$!parent) {}
    method first-name { $!parent!SUS::names[0] }
}

use Test;

# PDF::Class and PDF: the `compose` hook of an attribute adds a method unless
# the class has one already.

plan 5;

role Aliased {
    has $.alias is rw;
    method compose(Mu $package) {
        my $name = $.alias;
        $package.^add_method($name, method () { "added $name" })
            unless $package.^can($name);
    }
}
multi trait_mod:<is>(Attribute $a, :$aliased!) { $a does Aliased; $a.alias = $aliased }

role Named { method type {...} }
role Action does Named { has $.Type is aliased<type>; }

class Direct { also does Action; }
is Direct.new.type, 'added type', 'the hook supplies what a role requires';

class Two { also does Action; has $.S is aliased<subtype>; }
is Two.new.type, 'added type', 'beside another attribute with a hook';
is Two.new.subtype, 'added subtype', 'which adds its own';

class Own does Action { method type { 'own' } }
is Own.new.type, 'own', 'a method of the class satisfies the role';

class Kid is Own { has $.z is aliased<type>; }
is Kid.new.type, 'own', 'an inherited method is kept';

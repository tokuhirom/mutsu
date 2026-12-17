# A class HOW that, like Red's model HOW, reads the composing roles'
# attributes before running the ordinary class composition.
role Col { has %.args }
multi trait_mod:<is>(Attribute $a, :%col!) is export { $a does Col(%col) }

class RoleAttrPackageHOW is Metamodel::ClassHOW {
    method compose(Mu \type) {
        my @role-attrs = self.roles_to_compose(type).flatmap(*.^attributes);
        self.Metamodel::ClassHOW::compose(type)
    }
}

my package EXPORTHOW {
    package DECLARE {
        constant pmodel = RoleAttrPackageHOW;
    }
}

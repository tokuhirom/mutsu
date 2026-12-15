# A class named like its enclosing module is nested in it

`module Dn { class Dn {} }` declares `Dn::Dn`, as rakudo does, and as a
same-named class inside a class already did. The class used to be taken for
the module itself, so `Dn::Dn` did not exist and `Dn::Dn::C` died with
"Could not find symbol '&C'". A role declared the same way is nested too
(#22311).

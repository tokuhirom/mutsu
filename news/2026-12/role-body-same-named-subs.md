# Same-named subs of two role bodies

When a class did two roles whose bodies declare a `sub` of one name, the methods of both roles called
the first one. Each role's methods call their own now (#23933). The `.package`
of such a sub is its role.

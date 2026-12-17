# A role attribute's trait object belongs to each composing class

When a class HOW read the composing roles' attributes before the ordinary
composition (as Red's model HOW does), the second class composing a role
got a copy of a trait-mixed role attribute whose `.package` still named the
role's generic `$?CLASS`. Red's columns from a role composed into a second
model then pointed at `$?CLASS` and died with
`No such method 'as' for invocant of type 'Perl6::Metamodel::GenericHOW'` (#22449).

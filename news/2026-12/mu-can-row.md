# `.can` of a user class comes from `Mu.can`'s row

The instance method dispatcher no longer answers `.can` on an instance or a
type object of a user class by name; `Mu.can`'s row, which already answered
every other receiver, lists the candidates from the receiver's MRO
(ADR-11276 §9.225).

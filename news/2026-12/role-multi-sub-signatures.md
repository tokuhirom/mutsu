# Role composition keeps distinct sub-signatures

Two multi methods taking a Map can accept different keys or types inside
that Map. Role composition now compares those sub-signatures before dropping
a duplicate. This restores the query form of SQL::Abstract's source coercion
(#25364).

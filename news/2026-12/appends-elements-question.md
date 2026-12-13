# The push family is one named question

The VM's call-method ops listed `push | append | unshift | prepend` inline in
five places (native-element wrapping, hash-entry autovivification, typed
array autovivification). They now ask `method_table::appends_elements`, the
same question the method table's autovivification rows already use
(ADR-21132 D5), so the list is written once. No behaviour changes.

Part of #11276 and #21132 (D6 condition 2).

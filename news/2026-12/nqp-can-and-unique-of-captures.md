# `nqp::can` and `.unique` of Promises and Captures no longer slow down with size

`nqp::can` looked the method up from scratch on every call; the answer is now remembered until a class changes. `nqp::p6box_s`, `nqp::unbox_s`, `nqp::box_s` and `nqp::atpos_s` share the string instead of copying it. `.unique` and `.repeated` find equal Promises, Channels and Captures by hash, so their time grows with the number of elements and no longer with its square.

`P::` and `P::.keys` look only at the types under `P`, and a `use` in a routine body no longer copies the module's list of exports on every call.

`===` on two Captures now treats a Junction in one of them as a value of its own: `\(any(1, 2)) === \(1)` answered `True`.

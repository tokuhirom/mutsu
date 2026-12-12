# `Junction.THREAD` answers a junction of the results

`any(1, 2).THREAD({ $_ * 2 })` returned `Nil` (#20686): the row called the
code once per eigenstate for its effects and discarded the results. It now
collects them into a junction of the receiver's kind, `any(2, 4)`, as rakudo
does. An eigenstate whose call a matching `when` leaves with `succeed`
contributes the value `succeed` carries, and the remaining eigenstates still
run.

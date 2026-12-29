# `@a[$i]++` is fast

Stepping an array element (`@count[$i]++`, `--@a[$i]`) now writes the element directly when it is an `Int`, and loops that do so compile to machine code. It used to take about fifty times the instructions of `@a[$i] += 1`.

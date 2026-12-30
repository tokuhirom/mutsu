# Faster loops that assign in their condition

A variable assigned inside a condition or an arithmetic operand, as in
`while ($i = $i + 1) < $n`, no longer slows down every later use of it, and
its loop can run in a specialized body.

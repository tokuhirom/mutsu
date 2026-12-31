# A type that a loop body declares is new on every iteration

Above the body's own `my role R`, `my class R`, `my enum R` or `my subset R`, the name `R` means the type around the loop. That held on the first iteration only: `for 1, 2 { say R.m; my class R { method m { "in" } } }` asked the inner class on the second one. Now each iteration gives the name back.

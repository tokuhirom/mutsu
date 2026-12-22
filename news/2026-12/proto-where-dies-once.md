# A proto's dying `where` raises once

When a bodyless proto's `where` died, the fast dispatch path fell through to
the interpreter path, which ran the `where` again: a CATCH around the call
handled the error twice, and `throws-like` reported twice its planned tests.
The error from the first run is now raised directly, as a candidate's already
was (#22964).

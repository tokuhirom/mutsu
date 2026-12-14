### A custom trait on a role declared in a routine runs once

A `trait_mod:<is>` on a role declared inside a routine ran on every call of
the routine. It now runs once: at compile time for an `our` role, as in
rakudo, and on the first call for a `my` role (#22078).

### Reuse interned routine registry base names

Routine lookup now derives the base name of each interned registry key once.
Resolution, multi-family indexing, and scoped imports share that result, so
loading a module no longer reparses the same qualified names on every scan.
This preserves the registry and dispatch behavior while reducing warm module
load work.

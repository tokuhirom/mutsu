# Scripts that load a module start faster

The layout that keeps the code of short programs together in the binary was made
from scripts that load no module. It now also covers a test file, a JSON script
and what loading a precompiled module runs, so a script with `use Test` touches
about 16 MB less of the binary and starts about 0.7-0.9 ms (6-7%) sooner. Scripts without a
module are unchanged.

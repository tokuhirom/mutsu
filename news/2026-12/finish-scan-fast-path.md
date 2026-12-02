# A module without `=finish` no longer has every line scanned for it

Each module load sets `$=finish` to the module's own data section. Finding
it walked every source line, tracking heredoc bodies so that a `=finish`
inside one is not taken for the real thing. That cost two substring searches
per line, about 1.2M instructions for `Test` alone (#19821). Every answer
the walk can give is the offset of a `\n=finish`, so a unit that contains no
such text now settles it with one search.

On a non-incremental release build, `mutsu -e 'use Test'` drops from 34.7M
to 33.5M instructions (-3.3%).

Named regex subrule lookup now parses and caches its syntax in a runtime-free
leaf shared by the structural regex parser and matcher. The change preserves
silent calls, aliases, argument lists, and interpolation-call flags while
removing another runtime dependency from the parsed pattern representation.

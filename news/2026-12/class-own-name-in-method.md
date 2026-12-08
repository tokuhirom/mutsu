# A class names itself in its own methods over a caller's import

Terminal::Table's package-less `class Style` builds its default with
`Style.new(...)` inside `method default`. Called from Getopt::Advance, whose
modules import Getopt::Advance::Utils's own `class Style`, that `Style`
resolved to the caller's type: the bareword lookup walked the routine stack
and found the import of the calling module first. Inside a method of class
`C`, a bare `C` now names `C`, since the class declaration binds the name in
the scope that encloses every method, which no import of the calling code
reaches (#20529).

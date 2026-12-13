# A Date subclass's `self.bless(year => $y)` keeps the fields

`class D is Date { method new(:$y) { self.bless(year => $y, month => 2, day => 3) } }` gave a date of 1970-01-01: the bless stored each field in a container cell, and the Date and DateTime readers took only a bare `Int`, falling back to the epoch. They now read through the cell. Date::Calendars' `GregorianDate` is built this way, and its `t/99-megatest.rakutest` daycounts match rakudo again (#21664).

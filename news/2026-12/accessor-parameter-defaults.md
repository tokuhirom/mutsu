# A parameter default that reads an accessor needs no method call

`method m(:$x = $.width)` and `= self.width` read the attribute directly when
the class answers `width` with its generated accessor.

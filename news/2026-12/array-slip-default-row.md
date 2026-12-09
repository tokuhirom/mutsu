# An array's `.Slip` fills its holes through the row alone

`CallMethod` carried its own copy of "`.Slip` of an `is default` array fills
the holes with the default", which also replaced an element assigned `Any` on
purpose. The `Array` `Slip` row already fills holes by position, so the copy
is gone (ADR-11276 §9.256).

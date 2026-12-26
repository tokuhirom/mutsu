# A module's `my module V` and the program's `module V` stay apart

A call `V::f()` in a module that declares `my module V` could reach the
program's own `V::f`, and the other way round, depending on which was called
first or on the two routines having the same body. Each unit now reaches the
package it names (#24567).

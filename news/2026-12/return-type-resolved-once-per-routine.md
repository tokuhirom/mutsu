# A routine's return type is resolved once per routine

A routine with a return type that is not a plain core type
(`--> CArray[Str]`, `--> Point`) resolved that type on every call. It then
resolved it a second time in the check, and re-read the scope for each name
of the instance type-check memo's key. A sub whose return type can name
nothing an activation binds now caches the resolved type per registry
generation and declaring package (ADR-21102). Such a type names no type
capture, sigilless or other local, or constant of the scopes around it, and
is not compiled inside an `EVAL`. The memo key is computed once in the sub's
own scope.

On a release build, `sub f(--> CArray[Str]) { CArray[Str].new }` costs
11.2k instructions per call over the same sub without a return type, down
from 34.1k. 200,000 calls take 1.21x the untyped loop instead of 1.53x
(#21102).

# A `my sub` of a method no longer replaces an outer sub

`my sub v { 'outer' }; class A { method m { my sub v { 'inner' }; -> { v() } } }; A.m; say v()`
printed `inner`: when a closure that calls the method's own sub outlived the call, the sub stayed
registered after it. It is now lexical to the method, as it already was in a `sub` (ADR-23781).

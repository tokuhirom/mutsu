Subroutine registration now shares a precompiled declaration's parameter names and definitions with the installed routine when load-time type resolution leaves them unchanged. The routine's bytecode takes the same shared signature when it is first materialized. A declaration that resolves a type alias or class-relative type still receives its own corrected parameter definitions.

This removes repeated deep copies of ordinary signatures during module loading. Cold and warm precompilation runs now check named parameters and distinct multi candidates through the same test.

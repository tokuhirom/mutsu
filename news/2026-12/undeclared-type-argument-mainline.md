# An undeclared type argument stops the program before it runs

An undeclared name used as a type argument in the program's own unit (`my Array[Numerix] $x`) used to be accepted. The program ran, and the variable's type named the missing argument (`Array[Numerix]`). It is now rejected at compile time, as rakudo does (#20068):

```raku
my Array[Numerix] $x; say "ran";
# ===SORRY!=== Error while compiling -e
# Undeclared routine:
#     Numerix used at line 1
```

The mainline runs the same scan `EVAL` already ran (`first_undeclared_type_arg_in`). rakudo raises this error while parsing, so it is reported alone, ahead of the unit's other undeclared routines. The scan now also records the line of the use, in `EVAL` as well, where it used to say line 1. Like the undeclared-term check, a unit that imports names the scan cannot see is not judged.

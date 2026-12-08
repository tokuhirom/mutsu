# A role reached by importers only through the published compound-name head
# of `class Opt::Boolean` (Getopt::Advance::Option, #20544).
unit module ModuleHeadSmiley::Opt;
role Opt { }
class Opt::Boolean does Opt is export { }

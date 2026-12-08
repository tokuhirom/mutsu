# A role, and classes declared under its short name (Getopt::Advance's
# `role Option` / `class Option::Boolean`, #20505).
unit module CompoundNameHead::Opts;

role Opt { method kind() { 'opt' } }
class Opt::Flag does Opt { }
class Opt::Count does Opt { has $.n = 0 }

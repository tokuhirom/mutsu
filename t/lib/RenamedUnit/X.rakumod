# Loaded as `RenamedUnit::X`, but the file declares `unit module RenamedUnit`
# (Vikna's `Vikna/X.rakumod` declares `unit module Vikna`). The qualified class
# below is installed into CORE's `X` package, so an importer writes it as
# `X::Renamed::Stopped`.
unit module RenamedUnit;

class X::Renamed::Stopped is Exception {
    method message() { "stopped" }
}

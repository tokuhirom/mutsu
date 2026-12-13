use lib $?FILE.IO.parent(3).add('lib').Str;
use Test;

# `&Pkg::EXPORT::DEFAULT::name` of an exported multi is the routine the
# export package holds, as `Pkg::EXPORT::DEFAULT::<&name>` is. It read as
# `Any` (Test::Fluent binds `&Test::EXPORT::DEFAULT::ok` and friends to
# constants and calls them). Checked against rakudo.

need ExportedMultiByExportPackage;

plan 5;

isa-ok &ExportedMultiByExportPackage::EXPORT::DEFAULT::em-plain, Sub, 'an exported multi without a proto';
is &ExportedMultiByExportPackage::EXPORT::DEFAULT::em-plain(1), 'plain 1', '...is callable';
is &ExportedMultiByExportPackage::EXPORT::DEFAULT::em-proto(2), 'proto 2', 'an exported proto is callable';
my constant &bound = &ExportedMultiByExportPackage::EXPORT::DEFAULT::em-plain;
is bound(3), 'plain 3', 'a constant bound to it calls it';
isa-ok &ExportedMultiByExportPackage::no-such, Any, 'a missing qualified routine is still Any';

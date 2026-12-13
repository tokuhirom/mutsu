unit module ExportedMultiByExportPackage;
multi sub em-plain($x) is export { "plain $x" }
proto sub em-proto(|) is export {*}
multi sub em-proto($x) { "proto $x" }

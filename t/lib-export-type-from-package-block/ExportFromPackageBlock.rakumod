# No `unit` declarator: the exported types sit in a package block whose name
# is not the module's.
package Pkg {
    role Strm is export { }
    class BlobStrm does Strm is export { method hi { 'hi' } }
}

# The file declares a constant that a package of it imports under its name.
module BodyImportBesideFile::Takes {
    use BodyImportConstants;
    our sub known() { KV }
}
constant KV = 3;
module BodyImportBesideFile::Reads {
    our sub known() { KV }
}

use ImportedProtoKept::Own;
unit class ImportedProtoKept::User;
method by-value { my &f = &ipk; f(1, 2) }
method by-name { ipk(1, 2) }

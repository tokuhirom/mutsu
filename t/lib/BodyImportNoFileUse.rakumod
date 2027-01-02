module BINFImports {
    use BodyImportExporterEight;
    our sub known { KV }

    class Nearer {
        use BodyImportExporterNine;
        our sub known { KV }
        our sub in-variable { my $x = KV; $x }
        method asked { KV }
    }
}

module BINFOwn {
    constant KV = 3;
    our sub known { KV }
    our sub in-block { (1, 2).map({ KV }).join }

    class Inner {
        method asked { KV }
    }
}

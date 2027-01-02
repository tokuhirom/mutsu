use BodyImportExporterNine;

module BINImports {
    use BodyImportExporterEight;
    our sub known { KV }

    class Again {
        use BodyImportExporterNine;
        our sub known { KV }
        our sub in-block { (1, 2).map({ KV }).join }
        our sub in-default($z = (1, 2).map({ KV }).join) { $z }
        method asked { KV }
    }

    class Keeps {
        my \KV := 4;
        method asked { KV }
    }

    class Takes {
        our sub known { KV }
    }
}

module BINOwn {
    constant KV = 3;
    our sub known { KV }
    our sub in-block { (1, 2).map({ KV }).join }

    class Inner {
        method asked { KV }
    }
}

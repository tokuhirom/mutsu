unit class DeferredNestedImport::Outer;
use DeferredNestedImport::Provider;
method a { twice(1) }
method b { twice(2) }
method reads {
    (&twice.name, &twice(3), ::('&twice')(4), MY::<&twice>.defined,
     DeferredNestedImport::Outer::<&twice>.defined, EVAL('twice(5)'))
}
method callf { f() }

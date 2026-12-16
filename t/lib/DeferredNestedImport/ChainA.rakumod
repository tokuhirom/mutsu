unit class DeferredNestedImport::ChainA;
use DeferredNestedImport::ChainB;
use DeferredNestedImport::ChainC;
method via-a { DeferredNestedImport::ChainB.via-b ~ ' then ' ~ c-fn() }

Array `.map` with a runtime method name can now use compiled dispatch while
retaining the receiver for deferred callback writeback. Named Hash callbacks
continue to expose the original value containers through their Pairs.

# A method that calls a class's own sub no longer finds the caller's

A method hot enough to be compiled by the specializing tier looked the subs it
calls up from the package of whoever called it. When two classes each declare
a sub of the same name, a method of one called from a method of the other could
run the other class's sub and return its answer. The compiled body now
resolves names from the package of the class that declares the method, as the
method's frame does.

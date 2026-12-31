# Methods of a class that another thread made are as fast as any other

A class made while the program runs, such as the class of `P but R`, is known
to every thread. The note that the program itself declared it was kept by the
thread that made it only, so in all the others each method call on its objects
took the slow general path. The note is now shared too.

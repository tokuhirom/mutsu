use v6;
use Test;
use lib 't/lib';
use NativeInNestedClass;

# A native sub of a class inside a module is called by the class's short name
# from the module's own code (Cairo's `cairo_pdf_surface_t::create`).

plan 5;

is NativeInNestedClass::of-class(-3), 3, 'from a sub of the module';
is NativeInNestedClass::of-class(-4), 4, 'and once more';
is NativeInNestedClass::User.of-class(-5), 5, 'from a method of another class';
is NativeInNestedClass::of-package(-6), 6, 'the sub of a nested package';
is NativeInNestedClass::Inner::make(-7), 7, 'by its full name';

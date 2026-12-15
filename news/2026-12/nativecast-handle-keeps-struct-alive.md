# A pointer cast from a struct keeps the struct alive

`nativecast(SomePointer, $struct)` of a struct that Raku allocated now keeps
the struct alive for as long as the cast handle lives. Gnome::Gdk3's `RGBA`
builds an `N-GdkRGBA` in its `BUILD` and keeps only the cast handle. mutsu
freed the struct when `BUILD` returned, so `to-string` read freed memory
(`rgba(0,0,0,6.9e-310)`).

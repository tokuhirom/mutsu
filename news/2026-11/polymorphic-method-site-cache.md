# A polymorphic method-call site keeps one cached answer per receiver class

The method-call site cache (`vm_method_site_ic`) replays a site's method-call plan or accessor read in front of every dispatch layer. It held one answer per site. A site whose receivers alternate between classes therefore lost its answer on every class change, and each call walked the plain-method lane and installed a new entry. Two examples:

- poly-call's `$s.area` over circles, rectangles and triangles;
- bench-class's `$a.describe` over alternating `Animal`/`Dog` objects, and the `$.name`/`$.legs` reads inside `describe`.

The cache is now keyed by the site and the receiver class, so such a site keeps an answer for each class it sees. Each entry still re-checks its registry generations on every hit. The table starts over once it holds 4,096 entries, so a megamorphic site cannot grow it without bound.

Callgrind, profiling build (BENCH_DET):

| benchmark | before | after |
| --- | ---: | ---: |
| `poly-call` | 186.5M Ir | 161.5M Ir (-13.4%) |
| its allocations | 60,033 | 48,035 (-20%) |
| `bench-class` | 421.0M Ir | 404.6M Ir (-3.9%) |
| its allocations | 124,099 | 120,102 (-3.2%) |

In Analysis.scala, we built a composable query abstraction called Query[-A, +B] that transforms a Seq[A] into a Seq[B]. Queries can be combined using map, filter, and andThen, along with a reusable Query.sortBy helper. Q1–Q3 are expressed as compositions of these smaller queries, which keeps our logic easy to follow and reuse.

The variance annotations let Query fit together with more flexibility while staying type-safe. The -A marks the input type as contravariant: a Query[Any, Int] can safely be used where a Query[FoodOrder, Int] is expected, and without -A, assigning it would fail to compile (val q: Query[FoodOrder, Int] = anyQuery). The +B marks the output type as covariant: a Query[FoodOrder, TopNResult] can be used where a Query[FoodOrder, AnalysisResult] is expected since TopNResult is a subtype of AnalysisResult, and without +B, that would also fail to compile.

The main benefit is reuse and safety. Sorting and filtering logic is written once, and chaining incompatible query types with andThen gets caught at compile time instead of failing at runtime. The trade-off is extra abstraction: signatures like Query[-A, +B] and Ordering context bounds are harder to read than a plain rows.filter(...).map(...).sortBy(...) chain.

Run the D1 Tests with:

sbt "testOnly a2.QueryD1Tests"
In Analysis.scala, we built a composable query abstraction called Query[-A, +B] which helps to transform a Seq[A] into Seq[B].
The queries can be combined using map, filter and andThen. The Query helper also provides a reusable sortBy helper. It allows us 
to form small queries and chain them together which allows our logic to be easy to follow and reuse.

The variance annotation allow the query to fit together with flexibility. The -A marks the input type as contravariant: a query that
can accept Any can safely be used where a query expecting a FoodOrder is required.The +B marks the output type as covariant: a query 
that returns a TopNResult can be used where a query returning an AnalysisResult is expected, since TopNResult is a subtype of it.Without these annotations, Query would be invariant 
and the compiler would reject both cases, even though they are type-safe.

The main benefit is reuse and safety. Sorting and filtering logic is written once, and if two queries with mismatched types are joined using
andThen, the compiler reports the error at compile time rather than the program failing at runtime. The trade-off is added abstraction.
The syntax, such as [-A, +B] and the Ordering context bound, is harder to read than a plain rows.filter(...).map(...).sortBy(...) chain.
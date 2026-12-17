package a2.analysis

import scala.math.BigDecimal.RoundingMode

/** General-purpose, parametrically polymorphic collection and numeric helpers
  * shared across multiple analyses.
  */
object CollectionHelpers:

  /** Sorts `items` by `key` using the given `Ordering[K]` and returns up to the
    * first `n` elements.
    *
    * @param items
    *   input collection
    * @param n
    *   maximum number of elements to retain (values `<= 0` yield an empty
    *   sequence)
    * @param key
    *   sort-key extractor
    * @tparam A
    *   element type
    * @tparam K
    *   sort-key type with an implicit `Ordering`
    * @return
    *   at most `n` elements ordered by `key`
    */
  def topN[A, K: Ordering](items: Seq[A], n: Int)(key: A => K): Seq[A] =
    if n <= 0 then Seq.empty
    else items.sortBy(key).take(n)

  /** Rounds a finite `Double` to 2 decimal places using half-up rounding,
    * normalizing `-0.0` to `0.0`.
    *
    * @param value
    *   numeric value to round
    * @return
    *   value rounded to 2 decimal places
    */
  def round2(value: Double): Double =
    if value.isNaN || value.isInfinite then value
    else
      val rounded = BigDecimal.decimal(value).setScale(2, RoundingMode.HALF_UP).toDouble
      if rounded == 0.0 then 0.0 else rounded

  /** Computes the arithmetic mean of a sequence of numeric values.
    *
    * @param values
    *   numeric sequence
    * @param num
    *   `Numeric` typeclass instance for `A`
    * @tparam A
    *   numeric element type
    * @return
    *   `Some(mean)` if `values` is non-empty, or `None` if empty
    */
  def mean[A](values: Seq[A])(using num: Numeric[A]): Option[Double] =
    if values.isEmpty then None
    else
      val total = values.foldLeft(0.0)((acc, v) => acc + num.toDouble(v))
      Some(total / values.size)

  /** Computes the median of a sequence of numeric values.
    *
    * For an odd number of elements, returns the middle element; for an even
    * number of elements, returns the arithmetic mean of the two middle
    * elements.
    *
    * @param values
    *   numeric sequence
    * @param num
    *   `Numeric` typeclass instance for `A`
    * @tparam A
    *   numeric element type
    * @return
    *   `Some(median)` if `values` is non-empty, or `None` if empty
    */
  def median[A](values: Seq[A])(using num: Numeric[A]): Option[Double] =
    if values.isEmpty then None
    else
      val sorted = values.map(num.toDouble).sorted
      val size = sorted.size
      val mid = size / 2
      if size % 2 == 1 then Some(sorted(mid))
      else Some((sorted(mid - 1) + sorted(mid)) / 2.0)

  /** Groups elements by `keyFn` and applies `aggFn` to each group.
    *
    * @param items
    *   input collection
    * @param keyFn
    *   function extracting the grouping key
    * @param aggFn
    *   aggregation function applied to each group's elements
    * @tparam A
    *   input element type
    * @tparam K
    *   group key type
    * @tparam V
    *   aggregated value type
    * @return
    *   map from each group key to its aggregated value
    */
  def groupAndAggregate[A, K, V](items: Seq[A])(keyFn: A => K)(aggFn: Seq[A] => V): Map[K, V] =
    items.groupBy(keyFn).view.mapValues(aggFn).toMap
